{-# LANGUAGE MonoLocalBinds #-}

-- | Reading GHC syntax as terms: expressions and types. Tags are
-- resolved through a function given by the caller, so the readers are
-- pure in any 'Applicative'.
--
-- See Note [Reading terms] and Note [Terms] in "Macrame.Internal.Term".
module Macrame.Internal.Reader
  ( -- * Tags
    TagLookup (..),
    Tags,

    -- * Results
    Got (..),

    -- * Reading
    readExpr,
    readType,
    readExprUse,
    readTypeUse,

    -- * Literals
    overLiteral,
    literal,
    negated,
  )
where

import Data.Data (Data, gmapM)
import Data.Foldable (toList)
import Data.Functor.Compose (Compose (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.Builtin.Types (consDataConName, listTyConName, nilDataConName, unitDataCon)
import GHC.Core.DataCon (dataConName)
import GHC.Data.FastString (FastString, fsLit, unpackFS)
import GHC.Hs
  ( GhcPs,
    HsExpr (..),
    HsOuterTyVarBndrs (..),
    HsOverLit (..),
    HsSigType (..),
    HsTupArg (..),
    HsTupleSort (..),
    HsTyLit (..),
    HsType (..),
    HsWildCardBndrs (..),
    LHsExpr,
    LHsType,
    OverLitVal (..),
    PromotionFlag (..),
  )
import GHC.Hs qualified as Hs
import GHC.Parser.Annotation (LocatedN, getLocA, locA, noAnn, noAnnSrcSpan)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name (Name)
import GHC.Types.Name.Occurrence
  ( NameSpace,
    dataName,
    mkDataOccFS,
    occNameFS,
    occNameString,
    tcName,
  )
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SourceText
  ( FractionalLit (..),
    IntegralLit (..),
    SourceText (..),
    rationalFromFractionalLit,
  )
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
import GHC.Unit.Module (Module)
import GHC.Utils.Lexeme (isLexCon)
import GHC.Utils.Monad.State.Strict (State, runState, state)
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Clause (keywordOf)
import Macrame.Internal.Compat (stringLiteral)
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    AmbiguousTag (..),
    Diagnostic (..),
    Keyword (..),
    MalformedMetadata (..),
    MetadataProblem (..),
    TagReason,
    UnknownTag (..),
  )
import Macrame.Internal.Scope (Entity, toGlobal)
import Macrame.Internal.Term
  ( Code,
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Node (..),
    Piece (..),
    Sign (..),
    Syntax (..),
    TagRef (..),
    Term (..),
    code,
    noSyntaxInside,
    placeholder,
  )
import Macrame.Internal.Term qualified as Term
import Macrame.Internal.Walk (ExprUse (..), TypeUse (..), exprUse, typeUse)

{- Note [Reading terms]

Parentheses: (x) reads as x, so f (x) and f x are the same term. The
one exception is the head of an application: (C a) b is App (App C [a])
[b], not C a b.

Operator chains: the parser nests them to the left in expressions and
to the right in types. The reader flattens a chain (never through
parentheses) into its operands and operators, then:

1. Only ':': a list, if the last operand is a list ([], [..], or
   another such chain): a : b : [] and a : [b] are [a, b]. Else the
   chain is opaque (x : rest).
2. Only ':@' (unqualified, not promoted): metadata. The first operand
   is the term; each later one must be a tag, a constructor name alone
   or applied to its fields. The pieces go after the metadata the term
   already has, so (x :@ A) :@ B is x :@ A :@ B.
3. ':@' and some other operator: an error, naming the first other one.
4. Anything else is opaque.

Opaque code still holds work: in an argument of expand, ':@' always
means metadata, and uses of expand nested anywhere must be expanded.
So in opaque code, each site (a use, or a chain with ':@' among its
operators) is read as a term and replaced by a placeholder. The site
takes the parentheses around it with it. One pass finds the sites in
order and numbers them; a second reads them, so numbers and holes
agree. A pattern written with ':@' is not a chain and stays as it is,
as do sections like (:@ T).

Tags: the callback gets the name in the data namespace, as a tag is a
data constructor even when written in a type.
-}

-- | What a tag turned out to be.
data TagLookup
  = -- | A data constructor and its type: a shape, or a type GHC will
    -- reject anyway. For 'Macrame.Internal.Tags.constructorLookup', a
    -- data constructor and its type, not read as a shape.
    IsTag Entity Entity
  | -- | Not a data constructor in scope, or one that can't be a tag.
    TagRejected TagReason
  | -- | Several constructors of that name are in scope.
    TagAmbiguous Entity (NonEmpty Entity)
  | -- | Its type can't be a shape. The errors are already at the tag.
    TagBadShape (NonEmpty Diagnostic)

-- | Look up a tag. The name is in the data namespace.
type Tags m = LocatedN RdrName -> m TagLookup

-- | A result, or every error found.
data Got a = Got a | Rejected (NonEmpty Diagnostic)

instance Functor Got where
  fmap f g = case g of
    Got a -> Got (f a)
    Rejected ds -> Rejected ds

instance Applicative Got where
  pure = Got
  gf <*> ga = case (gf, ga) of
    (Got f, _) -> fmap f ga
    (Rejected a, Rejected b) -> Rejected (a <> b)
    (Rejected a, Got _) -> Rejected a

-- | Reading, in the caller's Applicative.
type Reading m = Compose m Got

-- | What the readers carry.
data Env m = Env {tags :: Tags m, here :: Module}

-- | Read an expression.
readExpr :: (Applicative m) => Tags m -> Module -> LHsExpr GhcPs -> m (Got Term)
readExpr tags here = getCompose . expr Env {tags, here}

-- | Read a type.
readType :: (Applicative m) => Tags m -> Module -> LHsType GhcPs -> m (Got Term)
readType tags here = getCompose . ty Env {tags, here}

-- | Read a use of @expand@ in an expression.
readExprUse :: (Applicative m) => Tags m -> Module -> ExprUse -> m (Got Term)
readExprUse tags here = getCompose . exprUseTerm Env {tags, here}

-- | Read a use of @expand@ in a type.
readTypeUse :: (Applicative m) => Tags m -> Module -> TypeUse -> m (Got Term)
readTypeUse tags here = getCompose . typeUseTerm Env {tags, here}

reject :: (Applicative m) => Diagnostic -> Reading m a
reject d = Compose (pure (Rejected (d :| [])))

plainAt :: (Applicative m) => SrcSpan -> Node -> Reading m Term
plainAt at n = pure (Term {at, metadata = [], node = n})

identifier :: Env m -> SrcSpan -> RdrName -> Identifier
identifier env at r = Identifier {name = r, at, writtenIn = env.here, referent = Nothing}

-- | An application spine without parentheses, as a term.
app :: (Applicative m) => SrcSpan -> Reading m Term -> [Reading m Term] -> Reading m Term
app at h args = case args of
  [] -> h
  a : as -> applied <$> h <*> a <*> sequenceA as
  where
    applied f x xs = Term {at, metadata = [], node = App f (x :| xs)}

-- Uses

exprUseTerm :: (Applicative m) => Env m -> ExprUse -> Reading m Term
exprUseTerm env u = useTerm env u.at u.expand u.macro <$> traverse (expr env) u.arguments

typeUseTerm :: (Applicative m) => Env m -> TypeUse -> Reading m Term
typeUseTerm env u = useTerm env u.at u.expand u.macro <$> traverse (ty env) u.arguments

useTerm :: Env m -> SrcSpan -> SrcSpan -> LocatedN RdrName -> [Term] -> Term
useTerm env at e (L l m) args =
  Term
    { at,
      metadata = [],
      node =
        Use
          Term.MkUse
            { expandAt = e,
              macro = identifier env (locA l) m,
              arguments = args
            }
    }

-- Expressions

expr :: (Applicative m) => Env m -> LHsExpr GhcPs -> Reading m Term
expr env le@(L l e)
  | Just u <- exprUse le = exprUseTerm env u
  | otherwise = case e of
      HsPar _ inner -> expr env inner
      HsVar _ (L nl r)
        | isExact (dataConName unitDataCon) r -> plain Unit
        | isExact nilDataConName r -> plain (List [])
        | otherwise -> plain (Ident (identifier env (locA nl) r))
      HsOverLit _ ol -> plain (Lit (overLiteral ol))
      HsLit _ lit | Just x <- literal lit -> plain (Lit x)
      NegApp _ (L _ (HsOverLit _ ol)) _
        | Just x <- negated (overLiteral ol) -> plain (Lit x)
      ExplicitList _ xs -> term . List <$> traverse (expr env) xs
      ExplicitTuple _ args Boxed
        | Just (a : b : cs) <- traverse present args ->
            (\x y zs -> term (Tuple x y zs))
              <$> expr env a
              <*> expr env b
              <*> traverse (expr env) cs
      ExprWithTySig _ x HsWC {hswc_body = L _ sig}
        | HsSig {sig_bndrs = HsOuterImplicit {}, sig_body = t} <- sig ->
            (\a b -> term (Annotated a b)) <$> expr env x <*> ty env t
      HsEmbTy _ HsWC {hswc_body = t} -> term . TypeForm <$> ty env t
      HsApp {}
        | sp <- exprSpine le [],
          not (isExpandHead sp.applied) ->
            app at (expr env sp.applied) (map (expr env) sp.args)
      OpApp {} | Just c <- exprChain le -> chain (exprLang env) c
      _ -> opaque env (ExprSyntax le) at
  where
    at = locA l
    plain = plainAt at
    term n = Term {at, metadata = [], node = n}
    present a = case a of
      Present _ x -> Just x
      _ -> Nothing
    isExpandHead h = case unLoc h of
      HsVar _ (L _ r) | Just ExpandWord <- keywordOf r -> True
      _ -> False

-- | An application without parentheses: the head and its arguments.
data Spine a = Spine {applied :: a, args :: [a]}

-- | The spine of an application. Parentheses end it.
exprSpine :: LHsExpr GhcPs -> [LHsExpr GhcPs] -> Spine (LHsExpr GhcPs)
exprSpine le args = case unLoc le of
  HsApp _ f a -> exprSpine f (a : args)
  _ -> Spine {applied = le, args}

-- | The chain under an operator application, if it has a name as its
-- operator. See Note [Reading terms].
exprChain :: LHsExpr GhcPs -> Maybe (Chain (LHsExpr GhcPs))
exprChain le = case flat le of
  (x, l : ls) -> Just Chain {whole = le, at = getLocA le, first = x, rest = l :| ls}
  _ -> Nothing
  where
    flat e = case unLoc e of
      OpApp _ a (L _ (HsVar _ (L _ op))) b ->
        let (x, r1) = flat a
            (y, r2) = flat b
            link = Link {operator = Operator {name = op, promoted = False}, operand = y}
         in (x, r1 ++ [link] ++ r2)
      _ -> (e, [])

stripPar :: LHsExpr GhcPs -> LHsExpr GhcPs
stripPar le = case unLoc le of
  HsPar _ inner -> stripPar inner
  _ -> le

exprLang :: (Applicative m) => Env m -> Lang m (LHsExpr GhcPs)
exprLang env =
  Lang
    { readTerm = expr env,
      spanOf = getLocA,
      listTail = exprTail,
      tagOf = exprTag . stripPar,
      opaqueAt = \le -> opaque env (ExprSyntax le),
      env = env
    }

-- | The elements of a list tail. See Note [Reading terms].
exprTail :: LHsExpr GhcPs -> Maybe [LHsExpr GhcPs]
exprTail le = case unLoc (stripPar le) of
  HsVar _ (L _ r) | isExact nilDataConName r -> Just []
  ExplicitList _ xs -> Just xs
  OpApp {}
    | Just c <- exprChain (stripPar le),
      all (isCons . (.operator)) c.rest ->
        consTail exprTail c
  _ -> Nothing

-- | A tag, alone or applied to fields.
exprTag :: LHsExpr GhcPs -> Maybe (TagUse (LHsExpr GhcPs))
exprTag le = case unLoc sp.applied of
  HsVar _ n | isTagName (unLoc n) -> Just TagUse {name = n, fields = sp.args}
  _ -> Nothing
  where
    sp = exprSpine le []

-- | A string or a character literal. Nothing for other literals.
literal :: Hs.HsLit GhcPs -> Maybe Literal
literal l = case l of
  Hs.HsChar st c ->
    Just Literal {written = sourceOr st (show c), value = CharLit c}
  _ -> case stringLiteral l of
    Just (st, s) ->
      Just Literal {written = sourceOr st (show s), value = StringLit s}
    Nothing -> Nothing

-- | An overloaded literal. Under NegativeLiterals it may be negative.
overLiteral :: HsOverLit GhcPs -> Literal
overLiteral ol = case ol.ol_val of
  HsIntegral il ->
    Literal {written, value = IntegerLit (signOf (il.il_neg || minus)) (abs il.il_value)}
    where
      (minus, written) = unsigned (sourceOr il.il_text (show (abs il.il_value)))
  HsFractional fl ->
    Literal
      { written,
        value = FractionalLit (signOf (fl.fl_neg || minus)) unsignedFl
      }
    where
      magnitude = abs (rationalFromFractionalLit fl)
      (minus, written) =
        unsigned (sourceOr fl.fl_text (show (fromRational magnitude :: Double)))
      unsignedFl =
        fl {fl_neg = False, fl_signi = abs fl.fl_signi, fl_text = SourceText written}
  -- The parser never makes this: it leaves strings to the renamer.
  HsIsString st s -> Literal {written = sourceOr st (show s), value = StringLit s}
  where
    signOf neg = if neg then Negative else Positive

-- | A positive number, made negative.
negated :: Literal -> Maybe Literal
negated l = case l.value of
  IntegerLit Positive i -> Just l {value = IntegerLit Negative i}
  FractionalLit Positive f -> Just l {value = FractionalLit Negative f}
  _ -> Nothing

-- | Drop a leading minus, and say whether there was one.
unsigned :: FastString -> (Bool, FastString)
unsigned fs = case unpackFS fs of
  '-' : rest -> (True, fsLit rest)
  _ -> (False, fs)

sourceOr :: SourceText -> String -> FastString
sourceOr st fallback = case st of
  SourceText fs -> fs
  NoSourceText -> fsLit fallback

-- Types

ty :: (Applicative m) => Env m -> LHsType GhcPs -> Reading m Term
ty env lt@(L l t)
  | Just u <- typeUse lt = typeUseTerm env u
  | otherwise = case t of
      HsParTy _ x -> ty env x
      HsDocTy _ x _ -> ty env x
      HsTyVar _ NotPromoted (L nl r)
        | isExact listTyConName r -> plain (List [])
        | otherwise -> plain (Ident (identifier env (locA nl) r))
      HsTyLit _ lit -> plain (Lit (tyLiteral lit))
      HsListTy _ x -> (\a -> term (List [a])) <$> ty env x
      HsExplicitListTy _ NotPromoted xs -> term . List <$> traverse (ty env) xs
      HsTupleTy _ HsBoxedOrConstraintTuple xs -> case xs of
        [] -> plain Unit
        [x] -> ty env x
        a : b : cs ->
          (\x y zs -> term (Tuple x y zs))
            <$> ty env a
            <*> ty env b
            <*> traverse (ty env) cs
      HsKindSig _ x k -> (\a b -> term (Annotated a b)) <$> ty env x <*> ty env k
      HsAppTy {}
        | sp <- typeSpine lt [],
          not (isExpandHead sp.applied) ->
            app at (ty env sp.applied) (map (ty env) sp.args)
      HsOpTy {} | Just c <- typeChain lt -> chain (typeLang env) c
      _ -> opaque env (TySyntax lt) at
  where
    at = locA l
    plain = plainAt at
    term n = Term {at, metadata = [], node = n}
    isExpandHead h = case unLoc h of
      HsTyVar _ _ (L _ r) | Just ExpandWord <- keywordOf r -> True
      _ -> False

typeSpine :: LHsType GhcPs -> [LHsType GhcPs] -> Spine (LHsType GhcPs)
typeSpine lt args = case unLoc lt of
  HsAppTy _ f a -> typeSpine f (a : args)
  _ -> Spine {applied = lt, args}

typeChain :: LHsType GhcPs -> Maybe (Chain (LHsType GhcPs))
typeChain lt = case flat lt of
  (x, l : ls) -> Just Chain {whole = lt, at = getLocA lt, first = x, rest = l :| ls}
  _ -> Nothing
  where
    flat t = case unLoc t of
      HsOpTy _ p a (L _ op) b ->
        let (x, r1) = flat a
            (y, r2) = flat b
            operator = Operator {name = op, promoted = isPromoted p}
            link = Link {operator, operand = y}
         in (x, r1 ++ [link] ++ r2)
      _ -> (t, [])
    isPromoted p = case p of
      IsPromoted -> True
      NotPromoted -> False

stripParTy :: LHsType GhcPs -> LHsType GhcPs
stripParTy lt = case unLoc lt of
  HsParTy _ inner -> stripParTy inner
  _ -> lt

typeLang :: (Applicative m) => Env m -> Lang m (LHsType GhcPs)
typeLang env =
  Lang
    { readTerm = ty env,
      spanOf = getLocA,
      listTail = typeTail,
      tagOf = typeTag . stripParTy,
      opaqueAt = \lt -> opaque env (TySyntax lt),
      env = env
    }

typeTail :: LHsType GhcPs -> Maybe [LHsType GhcPs]
typeTail lt = case unLoc (stripParTy lt) of
  HsTyVar _ NotPromoted (L _ r) | isExact listTyConName r -> Just []
  HsListTy _ x -> Just [x]
  HsExplicitListTy _ NotPromoted xs -> Just xs
  HsOpTy {}
    | Just c <- typeChain (stripParTy lt),
      all (isCons . (.operator)) c.rest ->
        consTail typeTail c
  _ -> Nothing

typeTag :: LHsType GhcPs -> Maybe (TagUse (LHsType GhcPs))
typeTag lt = case unLoc sp.applied of
  HsTyVar _ NotPromoted n
    | isTagName (unLoc n) -> Just TagUse {name = n, fields = sp.args}
  _ -> Nothing
  where
    sp = typeSpine lt []

tyLiteral :: HsTyLit GhcPs -> Literal
tyLiteral l = case l of
  HsNumTy st n ->
    Literal {written = sourceOr st (show n), value = IntegerLit Positive n}
  HsStrTy st s ->
    Literal {written = sourceOr st (show s), value = StringLit s}
  HsCharTy st c ->
    Literal {written = sourceOr st (show c), value = CharLit c}

-- Chains

-- | An operator chain, flattened: the first operand, then each
-- operator with the operand after it.
data Chain a = Chain {whole :: a, at :: SrcSpan, first :: a, rest :: NonEmpty (Link a)}

-- | An operator of a chain and the operand after it.
data Link a = Link {operator :: Operator, operand :: a}

-- | A tag and its fields, as written.
data TagUse a = TagUse {name :: LocatedN RdrName, fields :: [a]}

-- | An operator of a chain.
data Operator = Operator {name :: RdrName, promoted :: Bool}

-- | What the chain rules need from a syntax.
data Lang m a = Lang
  { readTerm :: a -> Reading m Term,
    spanOf :: a -> SrcSpan,
    -- | The elements, if it is a list tail.
    listTail :: a -> Maybe [a],
    -- | The tag and its fields, if it is one.
    tagOf :: a -> Maybe (TagUse a),
    opaqueAt :: a -> SrcSpan -> Reading m Term,
    env :: Env m
  }

isCons :: Operator -> Bool
isCons op = not op.promoted && isExact consDataConName op.name

isMetadata :: Operator -> Bool
isMetadata op =
  not op.promoted && case op.name of
    Unqual o -> occNameString o == ":@"
    _ -> False

-- | The elements of a cons chain that ends in a list tail.
consTail :: (a -> Maybe [a]) -> Chain a -> Maybe [a]
consTail tailOf c = case reverse (c.first : map (.operand) (toList c.rest)) of
  lastOne : before -> (reverse before ++) <$> tailOf lastOne
  [] -> Nothing

-- | Read a chain. See Note [Reading terms].
chain :: (Applicative m) => Lang m a -> Chain a -> Reading m Term
chain lang c
  | all isCons ops = case consTail lang.listTail c of
      Just xs -> list <$> traverse lang.readTerm xs
      Nothing -> whole
  | all isMetadata ops =
      (\t ps -> t {at = c.at, metadata = t.metadata ++ ps})
        <$> lang.readTerm c.first
        <*> traverse (piece lang . (.operand)) (toList c.rest)
  | any isMetadata ops,
    op : _ <- filter (not . isMetadata) ops =
      reject . MalformedMetadata $
        MkMalformedMetadata {at = c.at, problem = MixedOperator op.name}
  | otherwise = whole
  where
    ops = map (.operator) (toList c.rest)
    whole = lang.opaqueAt c.whole c.at
    list ts = Term {at = c.at, metadata = [], node = List ts}

-- | One piece of metadata: the operand after a ':@'.
piece :: (Applicative m) => Lang m a -> a -> Reading m Piece
piece lang x = case lang.tagOf x of
  Nothing ->
    reject . MalformedMetadata $
      MkMalformedMetadata {at = lang.spanOf x, problem = NotATag}
  Just u -> Piece <$> tagRef lang.env (toData u.name) <*> traverse lang.readTerm u.fields

-- | A tag, looked up.
tagRef :: (Applicative m) => Env m -> LocatedN RdrName -> Reading m TagRef
tagRef env n = Compose (judge <$> env.tags n)
  where
    at = getLocA n
    tag = unLoc n
    rejected d = Rejected (d :| [])
    judge l = case l of
      IsTag c t -> Got TagRef {written = n, constructor = c, shape = t}
      TagRejected reason -> rejected (UnknownTag MkUnknownTag {at, tag, reason})
      TagAmbiguous e es ->
        rejected . AmbiguousTag $
          MkAmbiguousTag
            { at,
              tag,
              candidates = Alternatives (toGlobal e) (fmap toGlobal es)
            }
      TagBadShape ds -> Rejected ds

-- | Whether a name can be a tag: a constructor name, plain or
-- qualified. Built-in syntax like (:) or (,) can't.
isTagName :: RdrName -> Bool
isTagName r = case r of
  Unqual o -> isLexCon (occNameFS o)
  Qual _ o -> isLexCon (occNameFS o)
  _ -> False

-- | The same name, in the data namespace.
toData :: LocatedN RdrName -> LocatedN RdrName
toData (L l r) = L l $ case r of
  Unqual o -> Unqual (mkDataOccFS (occNameFS o))
  Qual m o -> Qual m (mkDataOccFS (occNameFS o))
  _ -> r

isExact :: Name -> RdrName -> Bool
isExact n r = case r of
  Exact m -> m == n
  _ -> False

-- Opaque code

-- | A place in opaque code the plugin must read. See
-- Note [Reading terms].
data Site = ExprSite (LHsExpr GhcPs) | TySite (LHsType GhcPs)

-- | Opaque code: sites become placeholders, then are read.
opaque :: (Applicative m) => Env m -> Syntax -> SrcSpan -> Reading m Term
opaque env s at =
  (\hs -> Term {at, metadata = [], node = Code (mk hs)}) <$> traverse readSite sites
  where
    (swept, (_, found)) = runState (sweepSyntax s) (0, [])
    sites = reverse found
    mk :: [Term] -> Code
    mk = code env.here swept
    readSite site = case site of
      ExprSite e -> expr env e
      TySite t -> ty env t

-- | The sites found so far: how many, and the list, last first.
type Sweep = State (Int, [Site])

sweepSyntax :: Syntax -> Sweep Syntax
sweepSyntax s = case s of
  ExprSyntax e -> ExprSyntax <$> gmapM sweep e
  TySyntax t -> TySyntax <$> gmapM sweep t

-- | Replace each site by a placeholder. See Note [Reading terms].
sweep :: forall a. (Data a) => a -> Sweep a
sweep x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = sweepExpr x
  | Just Refl <- eqT @a @(LHsType GhcPs) = sweepType x
  | noSyntaxInside x = pure x
  | otherwise = gmapM sweep x

sweepExpr :: LHsExpr GhcPs -> Sweep (LHsExpr GhcPs)
sweepExpr le
  | isExprSite (stripPar le) = place <$> addSite (ExprSite le)
  | otherwise = gmapM sweep le
  where
    at = getLocA le
    place n = L (noAnnSrcSpan at) (HsVar noExtField (hole at n dataName))

sweepType :: LHsType GhcPs -> Sweep (LHsType GhcPs)
sweepType lt
  | isTypeSite (stripParTy lt) = place <$> addSite (TySite lt)
  | otherwise = gmapM sweep lt
  where
    at = getLocA lt
    place n = L (noAnnSrcSpan at) (HsTyVar noAnn NotPromoted (hole at n tcName))

-- | Number a site.
addSite :: Site -> Sweep Int
addSite site = state (\(n, sites) -> (n, (n + 1, site : sites)))

hole :: SrcSpan -> Int -> NameSpace -> LocatedN RdrName
hole at n ns = L (noAnnSrcSpan at) (placeholder n ns)

isExprSite :: LHsExpr GhcPs -> Bool
isExprSite le = case exprUse le of
  Just _ -> True
  Nothing -> maybe False (any (isMetadata . (.operator)) . (.rest)) (exprChain le)

isTypeSite :: LHsType GhcPs -> Bool
isTypeSite lt = case typeUse lt of
  Just _ -> True
  Nothing -> maybe False (any (isMetadata . (.operator)) . (.rest)) (typeChain lt)
