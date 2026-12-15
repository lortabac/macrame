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

import Data.Data (Data, gmapM, gmapQ)
import Data.Foldable (toList)
import Data.Functor.Compose (Compose (..))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (..))
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (TyCon, cast, eqT, typeOf, typeRep, typeRepTyCon)
import GHC.Builtin.Types (consDataConName, listTyConName, nilDataConName, unitDataCon)
import GHC.Core.DataCon (dataConName)
import GHC.Data.FastString (FastString, LexicalFastString (..), fsLit, unpackFS)
import GHC.Hs
  ( ArithSeqInfo,
    ConDecl (..),
    DataDefnCons (..),
    DerivClauseTys (..),
    DotFieldOcc (..),
    GhcPs,
    HsArg (..),
    HsConDeclGADTDetails,
    HsConDeclH98Details,
    HsDecl (..),
    HsExpr (..),
    HsFieldBind,
    HsOuterTyVarBndrs (..),
    HsOverLit (..),
    HsSigType (..),
    HsTupArg (..),
    HsTupleSort (..),
    HsTyLit (..),
    HsType (..),
    HsUntypedSplice (..),
    HsWildCardBndrs (..),
    LConDecl,
    LHsContext,
    LHsDecl,
    LHsExpr,
    LHsType,
    LHsTypeArg,
    LPat,
    OverLitVal (..),
    Pat (..),
    PromotionFlag (..),
    SpliceDecl (..),
    SpliceDecoration (..),
    StmtLR (..),
  )
import GHC.Hs qualified as Hs
import GHC.Parser.Annotation (LocatedN, SrcSpanAnnA, getLocA, locA, noAnn, noAnnSrcSpan)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name (Name)
import GHC.Types.Name.Occurrence
  ( NameSpace,
    dataName,
    mkDataOccFS,
    mkVarOccFS,
    occNameFS,
    occNameSpace,
    occNameString,
    tcName,
    varName,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrUnqual)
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
import Language.Haskell.Syntax.Basic (FieldLabelString (..))
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Clause (keywordOf, loopWordOf)
import Macrame.Internal.Compat (ConArgs (..), conPatArgs, stringLiteral)
import Macrame.Internal.Compat qualified as Compat
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    AmbiguousTag (..),
    Diagnostic (..),
    Keyword (..),
    LoopWord,
    LoopWordUse (..),
    MalformedMetadata (..),
    MalformedSpread (..),
    MetadataProblem (..),
    ReservedName (..),
    ReservedUse (..),
    SpreadForm (..),
    SpreadProblem (..),
    TagReason,
    UnknownTag (..),
    location,
  )
import Macrame.Internal.Scope (Entity, toGlobal)
import Macrame.Internal.Sort (Sort)
import Macrame.Internal.Term
  ( Bound (..),
    Code,
    Elements (..),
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
    SpreadOf (..),
    TypeUse (..),
    exprSpread,
    exprUse,
    lineUse,
    stripPar,
    typeSpread,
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

{- Note [Spreads]

Spreads count only in clauses (InClause): the body readers read in
that mode, the others don't. In module code, and in the arguments a use
copies into a body, spread is an ordinary name.

A spread form is spread x or Spread x with the bare word as the
function, Spread p as a pattern, a constructor named Spread, or a
record field whose only label is spread. It is always read as a
spread, never as a name.

In a part (a list, a tuple, an application) a spread reads as
Spreading. In opaque code it is a SpreadSite: the placeholder takes the
place of the element, its parentheses included, or of a field's type.
The construct words never reach the name check.

Parentheses: an argument can have any. An element of a list, a tuple
or a deriving list can have none: there they are not list syntax. A
context with one element keeps one pair, as the parser does.

A misplaced form gets one problem, the first that applies:

1. InExpand: a direct argument of expand;
2. the position: Misplaced UpperSpread for Spread out of its place,
   InOtherForm for the forms that take no spread, Misplaced
   LowerSpread elsewhere;
3. InParentheses;
4. MarkedField.

The checker adds InStructure. The span is the form; for a record field
it is the label.

A loop word used in any other way is ReservedName: LoopAsTag after
':@', LoopNamedMacro after expand, LoopAsName elsewhere.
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
    onTypeUse :: Maybe (TypeUse -> Term),
    mode :: Mode
  }

-- | Whether the readers read a clause: only there spreads and the loop
-- words count. See Note [Spreads].
data Mode = InClause | OutsideClause

-- | The readers' context, with no hook for uses, outside clauses.
envOf :: Tags m -> Module -> Variables -> Env m
envOf tags here variables =
  Env {tags, here, variables, onTypeUse = Nothing, mode = OutsideClause}

-- | The readers' context for a clause.
clauseEnv :: Tags m -> Module -> Variables -> Env m
clauseEnv tags here variables =
  Env {tags, here, variables, onTypeUse = Nothing, mode = InClause}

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
readBodyExpr tags here variables = getCompose . expr (clauseEnv tags here variables)

-- | Read a type body (inside @[t| |]@), with the head's variables.
readBodyType ::
  (Applicative m) => Tags m -> Module -> Variables -> LHsType GhcPs -> m (Got Term)
readBodyType tags here variables = getCompose . ty (clauseEnv tags here variables)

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
  getCompose (opaque (clauseEnv tags here variables) (DeclsSyntax ds) at)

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
  useMacro env u.macro
    *> (useTerm env AsExpression u.at u.expand u.macro <$> traverse arg u.arguments)
  where
    arg a
      | InClause <- env.mode, Just s <- exprSpread a' = inExpand s.form (getLocA a')
      | otherwise = expr env a
      where
        a' = stripPar a

typeUseTerm :: (Applicative m) => Env m -> TypeUse -> Reading m Term
typeUseTerm env u =
  useMacro env u.macro
    *> (useTerm env AsType u.at u.expand u.macro <$> traverse arg u.arguments)
  where
    arg a
      | InClause <- env.mode, Just s <- typeSpread a' = inExpand s.form (getLocA a')
      | otherwise = ty env a
      where
        a' = stripParTy a

-- | A spread as a direct argument of expand.
inExpand :: (Applicative m) => SpreadForm -> SrcSpan -> Reading m a
inExpand f at = reject (spreadError at (InExpand f))

-- | In a clause, the macro of a use can't be a loop word.
useMacro :: (Applicative m) => Env m -> LocatedN RdrName -> Reading m ()
useMacro env (L l r)
  | InClause <- env.mode,
    Just w <- loopWordOf r =
      reject (reservedLoop (locA l) w LoopNamedMacro)
  | otherwise = pure ()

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
  | InClause <- env.mode,
    Just s <- exprSpread le =
      reject (spreadError at (Misplaced s.form))
  | otherwise = case e of
      HsPar _ inner -> expr env inner
      HsVar _ n@(L _ r)
        | Just srt <- boundSort env.variables r -> pure (boundTerm n srt)
      HsVar _ (L nl r)
        | InClause <- env.mode,
          Just w <- loopWordOf r ->
            reject (reservedLoop (locA nl) w LoopAsName)
        | isExact (dataConName unitDataCon) r -> plain Unit
        | isExact nilDataConName r -> plain (List [])
        | otherwise -> plain (Ident (identifier env (locA nl) r))
      HsOverLit _ ol -> plain (Lit (overLiteral ol))
      HsLit _ lit | Just x <- literal lit -> plain (Lit x)
      NegApp _ (L _ (HsOverLit _ ol)) _
        | Just x <- negated (overLiteral ol) -> plain (Lit x)
      ExplicitList _ xs -> term . List <$> traverse (exprElement env NoParens) xs
      ExplicitTuple _ args Boxed
        | Just (a : b : cs) <- traverse present args ->
            (\x y zs -> term (Tuple x y zs))
              <$> exprElement env NoParens a
              <*> exprElement env NoParens b
              <*> traverse (exprElement env NoParens) cs
      ExprWithTySig _ x HsWC {hswc_body = L _ sig}
        | HsSig {sig_bndrs = HsOuterImplicit {}, sig_body = t} <- sig ->
            (\a b -> term (Annotated a b)) <$> expr env x <*> ty env t
      HsEmbTy _ HsWC {hswc_body = t} -> term . TypeForm <$> ty env t
      HsApp {}
        | sp <- exprSpine le [],
          not (isExpandHead sp.applied) ->
            case exprHead le of
              Just f | InClause <- env.mode -> reject (misplacedHead f)
              _ -> app at (expr env sp.applied) (map (exprElement env AnyParens) sp.args)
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

-- | A spread form at the head of an application spine, as in
-- @spread xs y@.
exprHead :: LHsExpr GhcPs -> Maybe (Form (LHsExpr GhcPs))
exprHead le = case unLoc le of
  HsApp _ f _ -> case exprSpread f of
    Just s -> Just Form {node = f, spread = s, parens = 0}
    Nothing -> exprHead f
  _ -> Nothing

-- | A spread form at the head of a spine is misplaced.
misplacedHead :: Form (GenLocated SrcSpanAnnA b) -> Diagnostic
misplacedHead f = spreadError (getLocA f.node) (Misplaced f.spread.form)

-- | Which parentheses may stand around a spread. See Note [Spreads].
data Parens = AnyParens | NoParens | OneParen

-- | Whether this many parentheses may stand there.
allows :: Parens -> Int -> Bool
allows p n = case p of
  AnyParens -> True
  NoParens -> n == 0
  OneParen -> n <= 1

-- | A spread form, maybe in parentheses: the form itself, and how many
-- parentheses.
data Form a = Form {node :: a, spread :: SpreadOf a, parens :: Int}

-- | A spread form in an expression, through parentheses.
exprForm :: LHsExpr GhcPs -> Maybe (Form (LHsExpr GhcPs))
exprForm = go 0
  where
    go n le = case unLoc le of
      HsPar _ inner -> go (n + 1) inner
      _ -> (\s -> Form {node = le, spread = s, parens = n}) <$> exprSpread le

-- | A spread form in a type, through parentheses.
typeForm :: LHsType GhcPs -> Maybe (Form (LHsType GhcPs))
typeForm = go 0
  where
    go n lt = case unLoc lt of
      HsParTy _ inner -> go (n + 1) inner
      _ -> (\s -> Form {node = lt, spread = s, parens = n}) <$> typeSpread lt

-- | Where a spread may stand, what is wrong with it, if anything. See
-- Note [Spreads].
placed :: Parens -> Form a -> Maybe SpreadProblem
placed p f = case f.spread.form of
  UpperSpread -> Just (Misplaced UpperSpread)
  LowerSpread
    | allows p f.parens -> Nothing
    | otherwise -> Just InParentheses

-- | What is wrong with a spread as the operand of another one, or in
-- another form that takes no spread.
otherForm :: SpreadForm -> SpreadProblem
otherForm f = case f of
  LowerSpread -> InOtherForm
  UpperSpread -> Misplaced UpperSpread

-- | A part that can be a spread: an argument, a list element, a tuple
-- part.
exprElement :: (Applicative m) => Env m -> Parens -> LHsExpr GhcPs -> Reading m Term
exprElement env p le = case exprForm le of
  Just f | InClause <- env.mode -> case placed p f of
    Just problem -> reject (spreadError (getLocA f.node) problem)
    Nothing -> spreading (getLocA f.node) <$> exprOperand env f.spread.operand
  _ -> expr env le

-- | The operand of a spread: not another spread.
exprOperand :: (Applicative m) => Env m -> LHsExpr GhcPs -> Reading m Term
exprOperand env le = case exprForm le of
  Just f -> reject (spreadError (getLocA f.node) (otherForm f.spread.form))
  Nothing -> expr env le

-- | Like 'exprElement', for types.
typeElement :: (Applicative m) => Env m -> Parens -> LHsType GhcPs -> Reading m Term
typeElement env p lt = case typeForm lt of
  Just f | InClause <- env.mode -> case placed p f of
    Just problem -> reject (spreadError (getLocA f.node) problem)
    Nothing -> spreading (getLocA f.node) <$> typeOperand env f.spread.operand
  _ -> ty env lt

-- | Like 'exprOperand', for types.
typeOperand :: (Applicative m) => Env m -> LHsType GhcPs -> Reading m Term
typeOperand env lt = case typeForm lt of
  Just f -> reject (spreadError (getLocA f.node) (otherForm f.spread.form))
  Nothing -> ty env lt

-- | A spread of a list, as a term.
spreading :: SrcSpan -> Term -> Term
spreading at x = Term {at, metadata = [], node = Spreading x}

-- | A misplaced spread.
spreadError :: SrcSpan -> SpreadProblem -> Diagnostic
spreadError at problem = MalformedSpread MkMalformedSpread {at, problem}

-- | A loop word used as something else.
reservedLoop :: SrcSpan -> LoopWord -> LoopWordUse -> Diagnostic
reservedLoop at w u = ReservedName MkReservedName {at, use = LoopWordMisused w u}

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
      readField = exprElement env AnyParens,
      spreadAt = \le -> (\f -> (f.spread.form, getLocA f.node)) <$> exprForm le,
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
  | InClause <- env.mode,
    Just s <- typeSpread lt =
      reject (spreadError at (Misplaced s.form))
  | otherwise = case t of
      HsParTy _ x -> ty env x
      HsDocTy _ x _ -> ty env x
      HsTyVar _ NotPromoted n@(L _ r)
        | Just srt <- boundSort env.variables r -> pure (boundTerm n srt)
      HsTyVar _ NotPromoted (L nl r)
        | InClause <- env.mode,
          Just w <- loopWordOf r ->
            reject (reservedLoop (locA nl) w LoopAsName)
        | isExact listTyConName r -> plain (List [])
        | otherwise -> plain (Ident (identifier env (locA nl) r))
      HsTyLit _ lit -> plain (Lit (tyLiteral lit))
      HsListTy _ x -> (\a -> term (List [a])) <$> typeElement env NoParens x
      HsExplicitListTy _ NotPromoted xs ->
        term . List <$> traverse (typeElement env NoParens) xs
      HsTupleTy _ HsBoxedOrConstraintTuple xs -> case xs of
        [] -> plain Unit
        [x] -> ty env x
        a : b : cs ->
          (\x y zs -> term (Tuple x y zs))
            <$> typeElement env NoParens a
            <*> typeElement env NoParens b
            <*> traverse (typeElement env NoParens) cs
      HsKindSig _ x k -> (\a b -> term (Annotated a b)) <$> ty env x <*> ty env k
      HsAppTy {}
        | sp <- typeSpine lt [],
          not (isExpandHead sp.applied) ->
            case typeHead lt of
              Just f | InClause <- env.mode -> reject (misplacedHead f)
              _ -> app at (ty env sp.applied) (map (typeElement env AnyParens) sp.args)
      HsOpTy {} | Just c <- typeChain lt -> chain (typeLang env) c
      _ -> opaque env (TySyntax lt) at
  where
    at = locA l
    plain = plainAt at
    term n = Term {at, metadata = [], node = n}
    isExpandHead h = case unLoc h of
      HsTyVar _ _ (L _ r) | Just ExpandWord <- keywordOf r -> True
      _ -> False

-- | Like 'exprHead', for types.
typeHead :: LHsType GhcPs -> Maybe (Form (LHsType GhcPs))
typeHead lt = case unLoc lt of
  HsAppTy _ f _ -> case typeSpread f of
    Just s -> Just Form {node = f, spread = s, parens = 0}
    Nothing -> typeHead f
  _ -> Nothing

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
      readField = typeElement env AnyParens,
      spreadAt = \lt -> (\f -> (f.spread.form, getLocA f.node)) <$> typeForm lt,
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
    -- | Read a field of a tag: it can be a spread.
    readField :: a -> Reading m Term,
    -- | The word and the span of a spread form, if it is one.
    spreadAt :: a -> Maybe (SpreadForm, SrcSpan),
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
  _
    | InClause <- lang.env.mode,
      Just (f, at) <- lang.spreadAt x ->
        reject (spreadError at (Misplaced f))
  Nothing ->
    reject . MalformedMetadata $
      MkMalformedMetadata {at = lang.spanOf x, problem = NotATag}
  Just u
    | InClause <- lang.env.mode,
      Just w <- loopWordOf (unLoc u.name) ->
        reject (reservedLoop (getLocA u.name) w LoopAsTag)
    | otherwise ->
        Piece <$> tagRef lang.env (toData u.name) <*> traverse lang.readField u.fields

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

-- | What the sweep finds: a site, or a spread or a loop word where it
-- can't be. See Note [Spreads].
data Swept = Found Site | Refused Diagnostic

-- | Opaque code: sites become placeholders, then are read.
opaque :: (Applicative m) => Env m -> Syntax -> SrcSpan -> Reading m Term
opaque env s at =
  (\hs -> Term {at, metadata = [], node = Code (mk hs)}) <$> traverse readSite sites
  where
    cx = SweepEnv {variables = env.variables, mode = env.mode}
    (swept, end) = runState (sweepSyntax cx s) SweepState {count = 0, found = []}
    sites = once (reverse end.found)
    -- One name can be met twice (a function's name and its equation's):
    -- one error is enough.
    once xs = case xs of
      [] -> []
      x@(Refused d) : rest -> x : once (filter (not . sameSpot d) rest)
      x : rest -> x : once rest
    sameSpot d x = case x of
      Refused e -> location d == location e
      Found _ -> False
    mk :: [Hole] -> Code
    mk = code env.here swept
    readSite x = case x of
      Refused d -> reject d
      Found site ->
        Hole site.kind <$> case site.found of
          AnExpr e -> expr env e
          AType t -> ty env t
          AName n srt -> pure (boundTerm n srt)
          ALine u -> exprUseTerm env u

-- | What the sweep carries: the head variables, and whether it is in
-- clause mode.
data SweepEnv = SweepEnv {variables :: Variables, mode :: Mode}

-- | What the sweep found so far.
data SweepState = SweepState
  { -- | How many sites: the number of the next one.
    count :: Int,
    -- | Last first.
    found :: [Swept]
  }

type Sweep = State SweepState

-- | The root is never a site itself, but its operator can be.
sweepSyntax :: SweepEnv -> Syntax -> Sweep Syntax
sweepSyntax cx s = case s of
  ExprSyntax e -> ExprSyntax <$> sweepExprChildren cx e
  TySyntax t -> TySyntax <$> sweepTypeChildren cx t
  DeclsSyntax ds -> DeclsSyntax <$> traverse (sweep cx) ds

-- | Replace each site by a placeholder. See Note [Reading terms] and
-- Note [Spreads].
sweep :: forall a. (Data a) => SweepEnv -> a -> Sweep a
sweep cx x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = sweepExpr cx x
  | Just Refl <- eqT @a @(LHsType GhcPs) = sweepType cx x
  | Just Refl <- eqT @a @(LHsDecl GhcPs) = sweepDecl cx x
  | Just Refl <- eqT @a @(HsUntypedSplice GhcPs) = case x of
      HsQuasiQuote {} -> pure x
      _ -> gmapM (sweep cx) x
  | Just Refl <- eqT @a @(LPat GhcPs) = sweepPat cx x
  | Just Refl <- eqT @a @(LocatedN RdrName) = sweepName cx NameSite x
  | InClause <- cx.mode, Just r <- sweepSpread cx x = r
  | noSyntaxInside x = pure x
  | otherwise = gmapM (sweep cx) x

-- | The constructs that hold spreads in declarations, and the forms
-- that take none. Nothing for anything else. See Note [Spreads].
sweepSpread :: forall a. (Data a) => SweepEnv -> a -> Maybe (Sweep a)
sweepSpread cx x
  | Just Refl <- eqT @a @(DataDefnCons (LConDecl GhcPs)) = Just (sweepCons cx x)
  | Just Refl <- eqT @a @(HsConDeclH98Details GhcPs) = Just (sweepH98Fields cx x)
  | Just Refl <- eqT @a @(HsConDeclGADTDetails GhcPs) =
      Compat.gadtRecordFields (traverse (sweepRecordField cx)) x
  | Just Refl <- eqT @a @[LHsTypeArg GhcPs] = Just (traverse (sweepFamilyArg cx) x)
  | Just Refl <- eqT @a @(LHsContext GhcPs) = Just (sweepContext cx x)
  | Just Refl <- eqT @a @(DerivClauseTys GhcPs) = case x of
      DctMulti y sigs -> Just (DctMulti y <$> traverse (sweepDerived cx) sigs)
      _ -> Nothing
  | Just Refl <- eqT @a @(ArithSeqInfo GhcPs) = Just (inOtherForm cx x)
  | Just Refl <- eqT @a @(StmtLR GhcPs GhcPs (LHsExpr GhcPs)) = case x of
      LastStmt {} -> Just (inOtherForm cx x)
      _ -> Nothing
  | Just Refl <- eqT @a @(DotFieldOcc GhcPs) = Just (dotLabel x)
  | typeRepTyCon (typeOf x) == fieldBindTyCon,
    Just (L l r) <- fieldLabel x,
    isSpreadLabel r =
      Just (x <$ refuse (locA l) (Misplaced LowerSpread))
  | otherwise = Nothing

-- | The label of a record dot, as in @r.f@ or @(.f)@: a loop word is
-- refused. It is no name, so 'sweepName' never sees it.
dotLabel :: DotFieldOcc GhcPs -> Sweep (DotFieldOcc GhcPs)
dotLabel d = case d of
  DotFieldOcc {dfoLabel = L l (FieldLabelString fs)}
    | Just w <- loopWordOf (mkRdrUnqual (mkVarOccFS fs)) -> d <$ refuseName (locA l) w
  _ -> pure d

-- | Note a spread that can't be where it is.
refuse :: SrcSpan -> SpreadProblem -> Sweep ()
refuse at p = noted (Refused (spreadError at p))

-- | Note a loop word used as a name.
refuseName :: SrcSpan -> LoopWord -> Sweep ()
refuseName at w = noted (Refused (reservedLoop at w LoopAsName))

-- | Note an error, with no number.
noted :: Swept -> Sweep ()
noted x = state (\st -> ((), SweepState {count = st.count, found = x : st.found}))

-- | Sweep the parts, where a spread is in another form.
inOtherForm :: (Data a) => SweepEnv -> a -> Sweep a
inOtherForm cx = gmapM (otherPart cx)

-- | A part of a form that takes no spread. See Note [Spreads].
otherPart :: forall b. (Data b) => SweepEnv -> b -> Sweep b
otherPart cx c
  | Just Refl <- eqT @b @(LHsExpr GhcPs),
    Just f <- exprForm c =
      c <$ refuse (getLocA f.node) (otherForm f.spread.form)
  | Just Refl <- eqT @b @(LHsType GhcPs),
    Just f <- typeForm c =
      c <$ refuse (getLocA f.node) (otherForm f.spread.form)
  | Just Refl <- eqT @b @[LHsType GhcPs] = traverse (otherPart cx) c
  | otherwise = sweep cx c

-- | A part that can be a spread, in an expression. The placeholder
-- takes the place of the part, its parentheses included.
exprElementSite :: SweepEnv -> Parens -> LHsExpr GhcPs -> Sweep (LHsExpr GhcPs)
exprElementSite cx p le = case exprForm le of
  Just f -> case placed p f of
    Just problem -> le <$ refuse (getLocA f.node) problem
    Nothing -> case exprForm f.spread.operand of
      Just g -> le <$ refuse (getLocA g.node) (otherForm g.spread.form)
      Nothing ->
        exprPlaceholder le
          <$> addSite (SpreadSite ExprElements) (AnExpr f.spread.operand)
  _ -> sweep cx le

-- | Like 'exprElementSite', for types.
typeElementSite ::
  SweepEnv -> Elements -> Parens -> LHsType GhcPs -> Sweep (LHsType GhcPs)
typeElementSite cx e p lt = case typeForm lt of
  Just f -> case placed p f of
    Just problem -> lt <$ refuse (getLocA f.node) problem
    Nothing -> maybe lt (typePlaceholder lt) <$> typeOperandSite e f.spread.operand
  _ -> sweep cx lt

-- | The site of a spread's operand, a type. Nothing if the operand is
-- itself a spread.
typeOperandSite :: Elements -> LHsType GhcPs -> Sweep (Maybe Int)
typeOperandSite e operand = case typeForm operand of
  Just g -> Nothing <$ refuse (getLocA g.node) (otherForm g.spread.form)
  Nothing -> Just <$> addSite (SpreadSite e) (AType operand)

-- | The constructors of a data declaration: @Spread xs@ is one.
sweepCons ::
  SweepEnv -> DataDefnCons (LConDecl GhcPs) -> Sweep (DataDefnCons (LConDecl GhcPs))
sweepCons cx d = case d of
  NewTypeCon c
    | namedSpread (unLoc c) -> NewTypeCon c <$ refuse (getLocA c) (Misplaced UpperSpread)
    | otherwise -> NewTypeCon <$> sweep cx c
  DataTypeCons b cs -> DataTypeCons b <$> traverse con cs
  where
    con lc@(L l c)
      | not (namedSpread c) = sweep cx lc
      | otherwise = case spreadField c of
          Nothing -> lc <$ refuse (locA l) (Misplaced UpperSpread)
          Just sf -> case Compat.fieldForm sf.field of
            Compat.BangField _ -> lc <$ refuse (locA l) (MarkedField UpperSpread)
            Compat.PlainField t ->
              maybe lc (\i -> L l (Compat.prefixConFrom sf.name [placed' t i sf.field] c))
                <$> typeOperandSite ConstructorElements t
    placed' t i = Compat.withFieldType (typePlaceholder t i)

-- | Whether a constructor declaration is named @Spread@.
namedSpread :: ConDecl GhcPs -> Bool
namedSpread c = case c of
  ConDeclH98 {con_name = L _ r} -> isSpreadCon r
  ConDeclGADT {con_names = ns} -> any (isSpreadCon . unLoc) ns
  where
    isSpreadCon r = case r of
      Unqual o -> occNameString o == "Spread"
      _ -> False

-- | The name and the field of @Spread x@.
data SpreadField = SpreadField {name :: LocatedN RdrName, field :: Compat.PrefixField}

-- | @Spread x@ in its one allowed form: Haskell 98, prefix, one field,
-- no forall, no context.
spreadField :: ConDecl GhcPs -> Maybe SpreadField
spreadField c = case c of
  ConDeclH98 {con_name = n, con_forall = False, con_ex_tvs = [], con_mb_cxt = Nothing}
    | Just [f] <- Compat.prefixFields c.con_args -> Just SpreadField {name = n, field = f}
  _ -> Nothing

-- | The fields of a Haskell 98 constructor: positional fields and
-- record fields can be spreads. Infix fields can't.
sweepH98Fields ::
  SweepEnv -> HsConDeclH98Details GhcPs -> Sweep (HsConDeclH98Details GhcPs)
sweepH98Fields cx d
  | Just r <- Compat.h98PrefixFields (traverse positional) d = r
  | Just r <- Compat.h98RecordFields (traverse (sweepRecordField cx)) d = r
  | otherwise = gmapM (sweep cx) d
  where
    positional f = case Compat.fieldForm f of
      Compat.PlainField t | Just g <- typeForm t -> case g.spread.form of
        UpperSpread -> f <$ refuse (getLocA g.node) (Misplaced UpperSpread)
        LowerSpread ->
          maybe f (\i -> Compat.withFieldType (typePlaceholder t i) f)
            <$> typeOperandSite TypeElements g.spread.operand
      Compat.BangField t | Just g <- typeForm t -> case g.spread.form of
        UpperSpread -> f <$ refuse (getLocA g.node) (Misplaced UpperSpread)
        LowerSpread -> f <$ refuse (getLocA g.node) (MarkedField LowerSpread)
      _ -> sweep cx f

-- | A record field declaration: @spread :: xs@, alone, is a spread.
sweepRecordField :: SweepEnv -> Compat.RecordFieldDecl -> Sweep Compat.RecordFieldDecl
sweepRecordField cx f = case Compat.recordFieldLabels f of
  [n@(L l r)] | isSpreadLabel r -> case Compat.recordFieldForm f of
    Compat.BangField _ -> f <$ refuse (locA l) (MarkedField LowerSpread)
    Compat.PlainField t ->
      maybe f (\i -> Compat.withRecordField n (typePlaceholder t i) f)
        <$> typeOperandSite FieldElements t
  _ -> sweep cx f

-- | Whether a field label is the word @spread@.
isSpreadLabel :: RdrName -> Bool
isSpreadLabel r = case r of
  Unqual o -> occNameString o == "spread"
  _ -> False

-- | An argument of a type or data family instance head.
sweepFamilyArg :: SweepEnv -> LHsTypeArg GhcPs -> Sweep (LHsTypeArg GhcPs)
sweepFamilyArg cx a = case a of
  HsValArg x t -> HsValArg x <$> typeElementSite cx TypeElements AnyParens t
  -- An argument after @ takes no spread.
  HsTypeArg x k -> HsTypeArg x <$> otherPart cx k
  _ -> sweep cx a

-- | A context: each element can be a spread. A single element keeps one
-- pair of parentheses.
sweepContext :: SweepEnv -> LHsContext GhcPs -> Sweep (LHsContext GhcPs)
sweepContext cx (L l ts) = L l <$> traverse (typeElementSite cx TypeElements p) ts
  where
    p = case ts of
      [_] -> OneParen
      _ -> NoParens

-- | An element of a deriving list. The placeholder takes the place of
-- the body of its signature.
sweepDerived :: SweepEnv -> Hs.LHsSigType GhcPs -> Sweep (Hs.LHsSigType GhcPs)
sweepDerived cx ls = case ls of
  L l (HsSig x bs b)
    | Just _ <- typeForm b ->
        L l . HsSig x bs <$> typeElementSite cx TypeElements NoParens b
  _ -> sweep cx ls

-- | The type of a record field in a construction, an update or a
-- pattern.
fieldBindTyCon :: TyCon
fieldBindTyCon = typeRepTyCon (typeRep (Proxy @HsFieldBind))

-- | The label of a record field in a construction, an update or a
-- pattern: the first name that is not on the right side.
fieldLabel :: (Data a) => a -> Maybe (LocatedN RdrName)
fieldLabel x = listToMaybe (concat (gmapQ label x))
  where
    label :: forall b. (Data b) => b -> [LocatedN RdrName]
    label c
      | Just (_ :: LHsExpr GhcPs) <- cast c = []
      | Just (_ :: LPat GhcPs) <- cast c = []
      | otherwise = namesIn c

-- | Every name inside.
namesIn :: forall a. (Data a) => a -> [LocatedN RdrName]
namesIn x = case cast x of
  Just n -> [n]
  Nothing -> concat (gmapQ namesIn x)

-- | Sweep an expression: a site, a misplaced spread, or its parts.
sweepExpr :: SweepEnv -> LHsExpr GhcPs -> Sweep (LHsExpr GhcPs)
sweepExpr cx le
  | InClause <- cx.mode,
    Just s <- exprSpread le =
      le <$ refuse (getLocA le) (Misplaced s.form)
  | isExprSite cx.variables (stripPar le) =
      exprPlaceholder le <$> addSite ExprSite (AnExpr le)
  | otherwise = sweepExprChildren cx le

-- | Sweep inside an expression. A head variable as an operator is an
-- operator site. In clause mode, the parts that can be spreads are
-- looked at first.
sweepExprChildren :: SweepEnv -> LHsExpr GhcPs -> Sweep (LHsExpr GhcPs)
sweepExprChildren cx le@(L l e) = case e of
  OpApp x a op b ->
    (\a' op' b' -> L l (OpApp x a' op' b')) <$> go a <*> operator op <*> go b
  SectionL x a op -> (\a' op' -> L l (SectionL x a' op')) <$> go a <*> operator op
  SectionR x op a -> (\op' a' -> L l (SectionR x op' a')) <$> operator op <*> go a
  _ | InClause <- cx.mode, Just r <- exprParts cx le -> r
  _ -> gmapM go le
  where
    go :: forall b. (Data b) => b -> Sweep b
    go = sweep cx
    operator op = case unLoc op of
      HsVar _ n@(L _ r)
        | Just srt <- boundSort cx.variables r ->
            exprPlaceholder op <$> addSite OperatorSite (AName n srt)
      _ -> go op

-- | The parts of an expression that can be spreads, or that take none.
-- Nothing for other expressions.
exprParts :: SweepEnv -> LHsExpr GhcPs -> Maybe (Sweep (LHsExpr GhcPs))
exprParts cx (L l e) = case e of
  HsApp x f a -> Just ((\f' a' -> L l (HsApp x f' a')) <$> go f <*> element AnyParens a)
  ExplicitList x xs -> Just (L l . ExplicitList x <$> traverse (element NoParens) xs)
  ExplicitTuple x args Boxed
    | all present args ->
        Just ((\as -> L l (ExplicitTuple x as Boxed)) <$> traverse component args)
  ExplicitTuple x args b ->
    Just ((\as -> L l (ExplicitTuple x as b)) <$> traverse (inOtherForm cx) args)
  HsAppType x f t ->
    Just ((\f' t' -> L l (HsAppType x f' t')) <$> go f <*> inOtherForm cx t)
  _ -> Nothing
  where
    go = sweep cx
    element = exprElementSite cx
    present a = case a of
      Present _ _ -> True
      _ -> False
    component a = case a of
      Present y c -> Present y <$> element NoParens c
      _ -> pure a

-- | The placeholder for hole n, where an expression stood.
exprPlaceholder :: LHsExpr GhcPs -> Int -> LHsExpr GhcPs
exprPlaceholder le n = L (noAnnSrcSpan at) (HsVar noExtField (hole at n dataName))
  where
    at = getLocA le

-- | The placeholder for hole n, where a type stood.
typePlaceholder :: LHsType GhcPs -> Int -> LHsType GhcPs
typePlaceholder lt n = L (noAnnSrcSpan at) (HsTyVar noAnn NotPromoted (hole at n tcName))
  where
    at = getLocA lt

-- | Like 'sweepExpr', for types.
sweepType :: SweepEnv -> LHsType GhcPs -> Sweep (LHsType GhcPs)
sweepType cx lt
  | InClause <- cx.mode,
    Just s <- typeSpread lt =
      lt <$ refuse (getLocA lt) (Misplaced s.form)
  | isTypeSite cx.variables (stripParTy lt) =
      typePlaceholder lt <$> addSite TypeSite (AType lt)
  | otherwise = sweepTypeChildren cx lt

-- | Sweep inside a type. A head variable as a type operator is an
-- operator site. In clause mode, the parts that can be spreads are
-- looked at first.
sweepTypeChildren :: SweepEnv -> LHsType GhcPs -> Sweep (LHsType GhcPs)
sweepTypeChildren cx lt@(L l t) = case t of
  HsOpTy x p a op b ->
    (\a' op' b' -> L l (HsOpTy x p a' op' b'))
      <$> sweep cx a
      <*> sweepName cx OperatorSite op
      <*> sweep cx b
  _ | InClause <- cx.mode, Just r <- typeParts cx lt -> r
  _ -> gmapM (sweep cx) lt

-- | Like 'exprParts', for types.
typeParts :: SweepEnv -> LHsType GhcPs -> Maybe (Sweep (LHsType GhcPs))
typeParts cx (L l t) = case t of
  HsAppTy x f a ->
    Just ((\f' a' -> L l (HsAppTy x f' a')) <$> sweep cx f <*> element AnyParens a)
  HsListTy x a -> Just (L l . HsListTy x <$> element NoParens a)
  HsExplicitListTy x p xs -> Just (L l . HsExplicitListTy x p <$> elements xs)
  HsTupleTy x HsBoxedOrConstraintTuple xs ->
    Just (L l . HsTupleTy x HsBoxedOrConstraintTuple <$> elements xs)
  HsTupleTy {} -> Just (L l <$> inOtherForm cx t)
  HsExplicitTupleTy {} -> Just (L l <$> inOtherForm cx t)
  HsAppKindTy x f k ->
    Just ((\f' k' -> L l (HsAppKindTy x f' k')) <$> sweep cx f <*> otherPart cx k)
  _ -> Nothing
  where
    element = typeElementSite cx TypeElements
    elements = traverse (element NoParens)

-- | A naked line that is a use is a line site. A $(..) line is not:
-- it is swept as any expression.
sweepDecl :: SweepEnv -> LHsDecl GhcPs -> Sweep (LHsDecl GhcPs)
sweepDecl cx ld = case ld of
  L l (SpliceD x (SpliceDecl y (L sl (HsUntypedSpliceExpr z e)) BareSplice))
    | Just u <- lineUse ld ->
        (\n -> L l (SpliceD x (SpliceDecl y (L sl (line n)) BareSplice)))
          <$> addSite LineSite (ALine u)
    where
      line n = HsUntypedSpliceExpr z (exprPlaceholder e n)
  _ -> gmapM (sweep cx) ld

-- | A head variable as a pattern variable is a pattern site. In clause
-- mode, @Spread p@ is a misplaced spread.
sweepPat :: SweepEnv -> LPat GhcPs -> Sweep (LPat GhcPs)
sweepPat cx lp = case lp of
  L l (VarPat x n@(L nl r))
    | Just srt <- boundSort cx.variables r ->
        (\i -> L l (VarPat x (L nl (placeholder i varName))))
          <$> addSite PatternSite (AName n srt)
  L l (ConPat _ (L _ (Unqual o)) args)
    | InClause <- cx.mode,
      occNameString o == "Spread",
      PrefixArgs [_] <- conPatArgs args ->
        lp <$ refuse (locA l) (Misplaced UpperSpread)
  _ -> gmapM (sweep cx) lp

-- | A head variable as a name. The placeholder keeps the name's
-- namespace. In clause mode, a loop word is refused.
sweepName :: SweepEnv -> SiteKind -> LocatedN RdrName -> Sweep (LocatedN RdrName)
sweepName cx k n@(L l r) = case r of
  Unqual o
    | Just srt <- boundSort cx.variables r ->
        (\i -> L l (placeholder i (occNameSpace o))) <$> addSite k (AName n srt)
    | InClause <- cx.mode, Just w <- loopWordOf r -> n <$ refuseName (locA l) w
  _ -> pure n

-- | Number a site.
addSite :: SiteKind -> Found -> Sweep Int
addSite k x = state $ \st ->
  ( st.count,
    SweepState {count = st.count + 1, found = Found Site {kind = k, found = x} : st.found}
  )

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
