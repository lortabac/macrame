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
    readTypeWith,
    readExprUse,
    readTypeUse,

    -- * Bodies
    Variables,
    readBodyExpr,
    readBodyType,
    readBodyDecls,
    isBound,
    boundSort,

    -- * Names
    isTagName,
    toData,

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
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.Builtin.Types (consDataConName, listTyConName, nilDataConName, unitDataCon)
import GHC.Core.DataCon (dataConName)
import GHC.Data.FastString (FastString, LexicalFastString (..), fsLit, unpackFS)
import GHC.Hs
  ( GhcPs,
    HsDecl (..),
    HsExpr (..),
    HsOuterTyVarBndrs (..),
    HsOverLit (..),
    HsSigType (..),
    HsTupArg (..),
    HsTupleSort (..),
    HsTyLit (..),
    HsType (..),
    HsUntypedSplice (..),
    HsWildCardBndrs (..),
    LHsDecl,
    LHsExpr,
    LHsType,
    LPat,
    OverLitVal (..),
    Pat (..),
    PromotionFlag (..),
    SpliceDecl (..),
    SpliceDecoration (..),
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
    occNameSpace,
    occNameString,
    tcName,
    varName,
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
import Macrame.Internal.Sort (Sort)
import Macrame.Internal.Term
  ( Bound (..),
    Code,
    Hole (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Node (..),
    Piece (..),
    Sign (..),
    SiteKind (..),
    Syntax (..),
    TagRef (..),
    Term (..),
    WrittenAs (..),
    code,
    noSyntaxInside,
    placeholder,
  )
import Macrame.Internal.Term qualified as Term
import Macrame.Internal.Walk
  ( ExprUse (..),
    TypeUse (..),
    exprUse,
    lineUse,
    stripPar,
    typeUse,
  )

{- Note [Reading terms]

Parentheses: (x) reads as x, so f (x) and f x are the same term. The
one exception is the head of an application: (C a) b is App (App C [a])
[b], not C a b.

Operator chains: the parser nests them to the left in expressions and
to the right in types. The reader flattens a chain (never through
parentheses) into its operands and operators, then:

1. Only ':': a list, if the last operand is a list ([], [..], or
   another such chain): a : b : [] and a : [b] are [a, b]. Else, if
   the last operand could have a list sort (a head variable, a use, or
   one of these with metadata), a ConsChain: x : expand h y. A last
   operand that is itself such a ':' chain in parentheses is
   flattened: x : (y : gs) is x : y : gs. Else the chain is opaque
   (x : rest). No sort is looked up.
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

Variables: a body is read with the variables its head binds and the
placeholders of its where part, by spelling. Where a part goes, a head
variable reads as a Bound. The name after expand is never one: the use
is found before its parts.

A hook can give the term of each use in a type, in place of reading
it. Then nothing inside the use is read.

Sites: in opaque code, a site is a use, a ':@' chain, or any place a
head variable stands. Also a naked line of a declaration quotation
that is a use. The kinds of site: see Note [Terms] in
"Macrame.Internal.Term". A head variable in an expression or a type
reads as a Bound; at any other site it becomes one without reading.

A use or a ':@' chain is a site before its operator is looked at, so
a ':@' chain stays one site. A quasi-quote is never looked into: its
quoter is no site. A record pun C {f} has one site, the label: the
parser's right side of a pun is a made-up name.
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

-- | The variables a head binds, and the placeholders of the clause, by
-- spelling, with their sorts.
type Variables = Map LexicalFastString Sort

-- | What the readers carry.
data Env m = Env
  { tags :: Tags m,
    here :: Module,
    variables :: Variables,
    -- | Gives the term of a use in a type, in place of reading it.
    onTypeUse :: Maybe (TypeUse -> Term)
  }

-- | The readers' context, with no hook for uses.
envOf :: Tags m -> Module -> Variables -> Env m
envOf tags here variables = Env {tags, here, variables, onTypeUse = Nothing}

-- | Read an expression.
readExpr :: (Applicative m) => Tags m -> Module -> LHsExpr GhcPs -> m (Got Term)
readExpr tags here = getCompose . expr (envOf tags here Map.empty)

-- | Read a type.
readType :: (Applicative m) => Tags m -> Module -> LHsType GhcPs -> m (Got Term)
readType tags here = getCompose . ty (envOf tags here Map.empty)

-- | Read a type, with the term of each use in it given by the
-- function: the use is not read.
readTypeWith ::
  (Applicative m) =>
  Tags m ->
  Module ->
  (TypeUse -> Term) ->
  LHsType GhcPs ->
  m (Got Term)
readTypeWith tags here hook =
  getCompose . ty (envOf tags here Map.empty) {onTypeUse = Just hook}

-- | Read a use of @expand@ in an expression.
readExprUse :: (Applicative m) => Tags m -> Module -> ExprUse -> m (Got Term)
readExprUse tags here =
  getCompose . exprUseTerm (envOf tags here Map.empty)

-- | Read a use of @expand@ in a type.
readTypeUse :: (Applicative m) => Tags m -> Module -> TypeUse -> m (Got Term)
readTypeUse tags here =
  getCompose . typeUseTerm (envOf tags here Map.empty)

-- | Read an expression body, with the head's variables.
readBodyExpr ::
  (Applicative m) => Tags m -> Module -> Variables -> LHsExpr GhcPs -> m (Got Term)
readBodyExpr tags here variables = getCompose . expr (envOf tags here variables)

-- | Read a type body (inside @[t| |]@), with the head's variables.
readBodyType ::
  (Applicative m) => Tags m -> Module -> Variables -> LHsType GhcPs -> m (Got Term)
readBodyType tags here variables = getCompose . ty (envOf tags here variables)

-- | Read a declarations body (inside @[d| |]@), with the head's
-- variables. Always opaque code; the span is the quotation's.
readBodyDecls ::
  (Applicative m) =>
  Tags m ->
  Module ->
  Variables ->
  SrcSpan ->
  [LHsDecl GhcPs] ->
  m (Got Term)
readBodyDecls tags here variables at ds =
  getCompose (opaque (envOf tags here variables) (DeclsSyntax ds) at)

-- | The sort of a head variable, if the name is one.
boundSort :: Variables -> RdrName -> Maybe Sort
boundSort vs r = case r of
  Unqual o -> Map.lookup (LexicalFastString (occNameFS o)) vs
  _ -> Nothing

-- | Whether a name is a head variable.
isBound :: Variables -> RdrName -> Bool
isBound vs r = case boundSort vs r of
  Just _ -> True
  Nothing -> False

-- | A head variable as a term.
boundTerm :: LocatedN RdrName -> Sort -> Term
boundTerm n s =
  Term {at = getLocA n, metadata = [], node = Bound MkBound {name = n, sort = s}}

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
exprUseTerm env u =
  useTerm env AsExpression u.at u.expand u.macro <$> traverse (expr env) u.arguments

typeUseTerm :: (Applicative m) => Env m -> TypeUse -> Reading m Term
typeUseTerm env u =
  useTerm env AsType u.at u.expand u.macro <$> traverse (ty env) u.arguments

useTerm ::
  Env m -> WrittenAs -> SrcSpan -> SrcSpan -> LocatedN RdrName -> [Term] -> Term
useTerm env written at e (L l m) args =
  Term
    { at,
      metadata = [],
      node =
        Use
          Term.MkUse
            { expandAt = e,
              macro = identifier env (locA l) m,
              arguments = args,
              written
            }
    }

-- Expressions

expr :: (Applicative m) => Env m -> LHsExpr GhcPs -> Reading m Term
expr env le@(L l e)
  | Just u <- exprUse le = exprUseTerm env u
  | otherwise = case e of
      HsPar _ inner -> expr env inner
      HsVar _ n@(L _ r)
        | Just srt <- boundSort env.variables r -> pure (boundTerm n srt)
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

exprLang :: (Applicative m) => Env m -> Lang m (LHsExpr GhcPs)
exprLang env =
  Lang
    { readTerm = expr env,
      spanOf = getLocA,
      listTail = exprTail,
      sortedTail = exprSortedTail env.variables,
      consChainOf = exprConsChain,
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

-- | Whether an operand could have a list sort: a use, a head
-- variable, or one of them with metadata. See Note [Reading terms].
exprSortedTail :: Variables -> LHsExpr GhcPs -> Bool
exprSortedTail vs le = case exprUse x of
  Just _ -> True
  Nothing -> case unLoc x of
    HsVar _ (L _ r) -> isBound vs r
    OpApp {}
      | Just c <- exprChain x,
        all (isMetadata . (.operator)) c.rest ->
          exprSortedTail vs c.first
    _ -> False
  where
    x = stripPar le

-- | The chain of an operand that is a ':' chain, through parentheses.
exprConsChain :: LHsExpr GhcPs -> Maybe (Chain (LHsExpr GhcPs))
exprConsChain le = case exprChain (stripPar le) of
  Just c | all (isCons . (.operator)) c.rest -> Just c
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
  | Just u <- typeUse lt = maybe (typeUseTerm env u) (\f -> pure (f u)) env.onTypeUse
  | otherwise = case t of
      HsParTy _ x -> ty env x
      HsDocTy _ x _ -> ty env x
      HsTyVar _ NotPromoted n@(L _ r)
        | Just srt <- boundSort env.variables r -> pure (boundTerm n srt)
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
      sortedTail = typeSortedTail env.variables,
      consChainOf = typeConsChain,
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

-- | Like 'exprSortedTail', for types.
typeSortedTail :: Variables -> LHsType GhcPs -> Bool
typeSortedTail vs lt = case typeUse x of
  Just _ -> True
  Nothing -> case unLoc x of
    HsTyVar _ NotPromoted (L _ r) -> isBound vs r
    HsOpTy {}
      | Just c <- typeChain x,
        all (isMetadata . (.operator)) c.rest ->
          typeSortedTail vs c.first
    _ -> False
  where
    x = stripParTy lt

-- | Like 'exprConsChain', for types.
typeConsChain :: LHsType GhcPs -> Maybe (Chain (LHsType GhcPs))
typeConsChain lt = case typeChain (stripParTy lt) of
  Just c | all (isCons . (.operator)) c.rest -> Just c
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
    -- | Whether it could have a list sort, as the tail of a ':' chain.
    sortedTail :: a -> Bool,
    -- | Its ':' chain, if it is one.
    consChainOf :: a -> Maybe (Chain a),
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

-- | The elements and the tail of a cons chain whose tail could have a
-- list sort. A ':' chain as the tail is flattened.
sortedCons :: Lang m a -> Chain a -> Maybe ([a], a)
sortedCons lang c = case reverse (c.first : map (.operand) (toList c.rest)) of
  lastOne : before
    | lang.sortedTail lastOne -> Just (reverse before, lastOne)
    | Just inner <- lang.consChainOf lastOne,
      Just (xs, t) <- sortedCons lang inner ->
        Just (reverse before ++ xs, t)
  _ -> Nothing

-- | Read a chain. See Note [Reading terms].
chain :: (Applicative m) => Lang m a -> Chain a -> Reading m Term
chain lang c
  | all isCons ops = case consTail lang.listTail c of
      Just xs -> list <$> traverse lang.readTerm xs
      Nothing -> case sortedCons lang c of
        Just (x : xs, t) ->
          (\ys u -> Term {at = c.at, metadata = [], node = ConsChain ys u})
            <$> traverse lang.readTerm (x :| xs)
            <*> lang.readTerm t
        _ -> whole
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

-- | A place in opaque code the plugin must read, and what stands
-- there. See Note [Reading terms].
data Site = Site {kind :: SiteKind, found :: Found}

-- | What stands at a site.
data Found
  = AnExpr (LHsExpr GhcPs)
  | AType (LHsType GhcPs)
  | -- | A head variable, as a name.
    AName (LocatedN RdrName) Sort
  | -- | A naked line that is a use.
    ALine ExprUse

-- | Opaque code: sites become placeholders, then are read.
opaque :: (Applicative m) => Env m -> Syntax -> SrcSpan -> Reading m Term
opaque env s at =
  (\hs -> Term {at, metadata = [], node = Code (mk hs)}) <$> traverse readSite sites
  where
    (swept, (_, found)) = runState (sweepSyntax env.variables s) (0, [])
    sites = reverse found
    mk :: [Hole] -> Code
    mk = code env.here swept
    readSite site =
      Hole site.kind <$> case site.found of
        AnExpr e -> expr env e
        AType t -> ty env t
        AName n srt -> pure (boundTerm n srt)
        ALine u -> exprUseTerm env u

-- | The sites found so far: how many, and the list, last first.
type Sweep = State (Int, [Site])

-- | The root is never a site itself, but its operator can be.
sweepSyntax :: Variables -> Syntax -> Sweep Syntax
sweepSyntax vs s = case s of
  ExprSyntax e -> ExprSyntax <$> sweepExprChildren vs e
  TySyntax t -> TySyntax <$> sweepTypeChildren vs t
  DeclsSyntax ds -> DeclsSyntax <$> traverse (sweep vs) ds

-- | Replace each site by a placeholder. See Note [Reading terms].
sweep :: forall a. (Data a) => Variables -> a -> Sweep a
sweep vs x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = sweepExpr vs x
  | Just Refl <- eqT @a @(LHsType GhcPs) = sweepType vs x
  | Just Refl <- eqT @a @(LHsDecl GhcPs) = sweepDecl vs x
  | Just Refl <- eqT @a @(HsUntypedSplice GhcPs) = case x of
      HsQuasiQuote {} -> pure x
      _ -> gmapM (sweep vs) x
  | Just Refl <- eqT @a @(LPat GhcPs) = sweepPat vs x
  | Just Refl <- eqT @a @(LocatedN RdrName) = sweepName vs NameSite x
  | noSyntaxInside x = pure x
  | otherwise = gmapM (sweep vs) x

sweepExpr :: Variables -> LHsExpr GhcPs -> Sweep (LHsExpr GhcPs)
sweepExpr vs le
  | isExprSite vs (stripPar le) = exprPlaceholder le <$> addSite ExprSite (AnExpr le)
  | otherwise = sweepExprChildren vs le

-- | Sweep inside an expression. A head variable as an operator is an
-- operator site.
sweepExprChildren :: Variables -> LHsExpr GhcPs -> Sweep (LHsExpr GhcPs)
sweepExprChildren vs le@(L l e) = case e of
  OpApp x a op b ->
    (\a' op' b' -> L l (OpApp x a' op' b')) <$> go a <*> operator op <*> go b
  SectionL x a op -> (\a' op' -> L l (SectionL x a' op')) <$> go a <*> operator op
  SectionR x op a -> (\op' a' -> L l (SectionR x op' a')) <$> operator op <*> go a
  _ -> gmapM go le
  where
    go :: forall b. (Data b) => b -> Sweep b
    go = sweep vs
    operator op = case unLoc op of
      HsVar _ n@(L _ r)
        | Just srt <- boundSort vs r ->
            exprPlaceholder op <$> addSite OperatorSite (AName n srt)
      _ -> go op

-- | The placeholder for hole n, where an expression stood.
exprPlaceholder :: LHsExpr GhcPs -> Int -> LHsExpr GhcPs
exprPlaceholder le n = L (noAnnSrcSpan at) (HsVar noExtField (hole at n dataName))
  where
    at = getLocA le

sweepType :: Variables -> LHsType GhcPs -> Sweep (LHsType GhcPs)
sweepType vs lt
  | isTypeSite vs (stripParTy lt) = place <$> addSite TypeSite (AType lt)
  | otherwise = sweepTypeChildren vs lt
  where
    at = getLocA lt
    place n = L (noAnnSrcSpan at) (HsTyVar noAnn NotPromoted (hole at n tcName))

-- | Sweep inside a type. A head variable as a type operator is an
-- operator site.
sweepTypeChildren :: Variables -> LHsType GhcPs -> Sweep (LHsType GhcPs)
sweepTypeChildren vs lt@(L l t) = case t of
  HsOpTy x p a op b ->
    (\a' op' b' -> L l (HsOpTy x p a' op' b'))
      <$> sweep vs a
      <*> sweepName vs OperatorSite op
      <*> sweep vs b
  _ -> gmapM (sweep vs) lt

-- | A naked line that is a use is a line site. A $(..) line is not:
-- it is swept as any expression.
sweepDecl :: Variables -> LHsDecl GhcPs -> Sweep (LHsDecl GhcPs)
sweepDecl vs ld = case ld of
  L l (SpliceD x (SpliceDecl y (L sl (HsUntypedSpliceExpr z e)) BareSplice))
    | Just u <- lineUse ld ->
        (\n -> L l (SpliceD x (SpliceDecl y (L sl (line n)) BareSplice)))
          <$> addSite LineSite (ALine u)
    where
      line n = HsUntypedSpliceExpr z (exprPlaceholder e n)
  _ -> gmapM (sweep vs) ld

-- | A head variable as a pattern variable is a pattern site.
sweepPat :: Variables -> LPat GhcPs -> Sweep (LPat GhcPs)
sweepPat vs lp = case lp of
  L l (VarPat x n@(L nl r))
    | Just srt <- boundSort vs r ->
        (\i -> L l (VarPat x (L nl (placeholder i varName))))
          <$> addSite PatternSite (AName n srt)
  _ -> gmapM (sweep vs) lp

-- | A head variable as a name. The placeholder keeps the name's
-- namespace.
sweepName :: Variables -> SiteKind -> LocatedN RdrName -> Sweep (LocatedN RdrName)
sweepName vs k n@(L l r) = case r of
  Unqual o
    | Just srt <- boundSort vs r ->
        (\i -> L l (placeholder i (occNameSpace o))) <$> addSite k (AName n srt)
  _ -> pure n

-- | Number a site.
addSite :: SiteKind -> Found -> Sweep Int
addSite k x = state (\(n, sites) -> (n, (n + 1, Site {kind = k, found = x} : sites)))

hole :: SrcSpan -> Int -> NameSpace -> LocatedN RdrName
hole at n ns = L (noAnnSrcSpan at) (placeholder n ns)

-- | A use, a chain with ':@', or a head variable.
isExprSite :: Variables -> LHsExpr GhcPs -> Bool
isExprSite vs le = case exprUse le of
  Just _ -> True
  Nothing -> case unLoc le of
    HsVar _ (L _ r) | isBound vs r -> True
    _ -> maybe False (any (isMetadata . (.operator)) . (.rest)) (exprChain le)

isTypeSite :: Variables -> LHsType GhcPs -> Bool
isTypeSite vs lt = case typeUse lt of
  Just _ -> True
  Nothing -> case unLoc lt of
    HsTyVar _ NotPromoted (L _ r) | isBound vs r -> True
    _ -> maybe False (any (isMetadata . (.operator)) . (.rest)) (typeChain lt)
