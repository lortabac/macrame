{-# LANGUAGE MonoLocalBinds #-}

-- | Reading the heads of macro clauses: each pattern against the sort
-- of its place. Tags are looked up through functions given by the
-- caller, so reading is pure in any 'Monad'.
--
-- See Note [Reading heads].
module Macrame.Internal.Pattern
  ( -- * Patterns
    Pattern (..),
    Form (..),
    Annotation (..),
    PiecePattern (..),
    Variable (..),
    spelling,
    Head (..),

    -- * Reading
    Lookups (..),
    Env (..),
    Position (..),
    readHead,
    readPattern,
    variablesOf,
    isTestSort,

    -- * Printing
    pprPattern,
  )
where

import Data.Foldable (toList)
import Data.Functor.Compose (Compose (..))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Builtin.Types (consDataConName, nilDataConName, unitDataCon)
import GHC.Core.DataCon (dataConName)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Hs
  ( GhcPs,
    HsPatSigType (..),
    HsType (..),
    LHsType,
    LPat,
    Pat (..),
    PromotionFlag (..),
  )
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name (Name)
import GHC.Types.Name.Occurrence (isTvOcc, occNameFS, occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, combineSrcSpans, unLoc)
import GHC.Unit.Module (Module)
import GHC.Utils.Lexeme (isLexCon, isLexConId)
import GHC.Utils.Outputable
  ( SDoc,
    brackets,
    char,
    comma,
    empty,
    ftext,
    hsep,
    parens,
    pprPrefixOcc,
    punctuate,
    text,
    (<+>),
    (<>),
  )
import Macrame.Internal.Compat (ConArgs (..), conPatArgs)
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    AmbiguousTag (..),
    Diagnostic (..),
    HeadProblem (..),
    LoopWord (..),
    LoopWordUse (..),
    MalformedMacroHead (..),
    MalformedMetadata (..),
    MetadataProblem (..),
    Mismatch (..),
    PatternKind (..),
    Place (..),
    ReservedName (..),
    ReservedUse (..),
    Shown (..),
    SortAt (..),
    SortMismatch (..),
    SortProblem (..),
    TagReason (..),
    TwoSorts (..),
    UnknownTag (..),
    WrongFieldCount (..),
  )
import Macrame.Internal.Reader (TagLookup (..), Tags, literal, negated, overLiteral)
import Macrame.Internal.Report (patternFound)
import Macrame.Internal.Scope (Entity, toGlobal)
import Macrame.Internal.Signature (Verdict (..))
import Macrame.Internal.Sort (Leaf (..), ShapeDecl (..), Sort, Tag (..), pprSort)
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Term
  ( Identifier (..),
    Literal (..),
    LiteralValue (..),
    TagRef (..),
    isNegative,
  )
import Prelude hiding ((<>))

{- Note [Reading heads]

Each pattern of a head is read against the sort of its parameter, and
each variable gets the sort of its place. The result is a Verdict, as
for signatures:

- Readable: the patterns.
- Unreadable: every error found, from all the patterns.
- Blocked: a tag after ':@' whose type GHC will reject (a field names
  something not in scope, a synonym cycle, ...). The macro is then
  suspended, as for a bad signature, and GHC reports the real error.
  The blockers point at the tag. Blockers win over errors.

Parentheses are dropped before anything else; the pattern keeps the
span as written. A chain of operators is flattened (never through
parentheses) and read with the rules of terms: only ':' is a list;
only ':@' (unqualified) is metadata, and (x :@ A) :@ B is x :@ A :@ B;
':@' with another operator is an error; any other operator is a
pattern a clause can't have.

A tag after ':@' is looked up in full, and its type read as a shape
for the sorts of its fields. A tag at a shape is only resolved and its
type found (the IsTag of constructorLookup is not read as a shape):
it must be one of the shape's constructors. A real constructor of
another type, like Just, is a pattern of the wrong sort. Both resolve
in the scope of the macro's signature.

The loop words come first: each and spread as a variable, Each and
Spread as a name or a tag. Qualified forms are ordinary names. A
variable spelled macro or expand is reported by the walk of the
module, so it is read here as any other.

A variable may appear twice: then both places must have the same
sort, and matching tests that both terms are the same.
-}

-- * Patterns

-- | A pattern of a head, read against the sort of its place. 'at' is
-- the span as written, parentheses included.
data Pattern = Pattern {at :: SrcSpan, sort :: Sort, form :: Form}

-- | The forms of a pattern.
data Form
  = -- | @_@.
    Wild
  | -- | @x@, or an uppercase @T@ at @Con@.
    Var Variable
  | -- | @x\@p@.
    As Variable Pattern
  | -- | @p :\@ q1 :\@ ... :\@ qn@, pieces in source order.
    Tagged Pattern (NonEmpty PiecePattern)
  | -- | @[p1, ..., pn]@ or @[]@.
    ListOf [Pattern]
  | -- | @p : ps@; @ps@ has the sort of the list.
    Cons Pattern Pattern
  | -- | @(p1, p2, ...)@, two or more parts.
    TupleOf Pattern Pattern [Pattern]
  | -- | @()@.
    UnitOf
  | -- | @(p :: t)@.
    AnnotatedBy Pattern Annotation
  | -- | At a shape: one of its tags, its fields read against their sorts.
    NodeOf TagRef [Pattern]
  | -- | A test at @Str@, @Expr@ or @Ty@.
    LitOf Literal
  | -- | A test at @Expr@ or @Ty@: @C p1 .. pn@, the name as written.
    ConOf Identifier [Pattern]

-- | The right side of @::@ in a pattern.
data Annotation = TypeVar Variable | TypeWild

-- | A piece of metadata in a pattern: @Key k@.
data PiecePattern = PiecePattern {tag :: TagRef, fields :: [Pattern]}

-- | A variable of a head, with the sort of its place.
data Variable = Variable {name :: LocatedN RdrName, sort :: Sort}

-- | How a variable is written: @T@ and @t@ are two variables.
spelling :: Variable -> LexicalFastString
spelling v = LexicalFastString (occNameFS (rdrNameOcc (unLoc v.name)))

-- | A head, read.
data Head = Head
  { patterns :: [Pattern],
    -- | Every place that binds a variable, in order.
    occurrences :: [Variable],
    -- | The variables by spelling, at their first place.
    variables :: Map LexicalFastString Variable
  }

-- * Reading

-- | What reading needs from outside.
data Lookups m = Lookups
  { -- | A tag after @:\@@: resolved, and its type read as a shape.
    tag :: Tags m,
    -- | A tag at a shape: resolved, and its type found but not read.
    constructor :: LocatedN RdrName -> m TagLookup,
    -- | A data type read as a shape, with errors and blockers at the
    -- tag.
    shape :: LocatedN RdrName -> Entity -> m (Verdict ShapeDecl)
  }

-- | What the reader carries.
data Env m = Env
  { lookups :: Lookups m,
    -- | The module being compiled.
    here :: Module,
    -- | A pattern, for a message.
    shown :: LPat GhcPs -> Shown
  }

-- | Reading, in the caller's Monad.
type Reading m = Compose m Verdict

-- | A pattern of a head and the sort of its parameter.
data Position = Position {sort :: Sort, written :: LPat GhcPs}

-- | Read the patterns of a head against their sorts. See
-- Note [Reading heads].
readHead :: (Monad m) => Env m -> [Position] -> m (Verdict Head)
readHead env ps = do
  verdicts <- traverse (\p -> readPattern env p.sort p.written) ps
  let pats = [x | Readable x <- verdicts]
      occurrences = concatMap variablesOf pats
      (variables, problems) = collectVariables occurrences
      -- The patterns that read still say if a variable has two sorts.
      twoSorts = case problems of
        [] -> pure ()
        d : ds -> Unreadable (d :| ds)
  pure $
    (\ys () -> Head {patterns = ys, occurrences, variables})
      <$> sequenceA verdicts
      <*> twoSorts

-- | Read one pattern against a sort.
readPattern :: (Monad m) => Env m -> Sort -> LPat GhcPs -> m (Verdict Pattern)
readPattern env s = getCompose . pat env s

-- | The places of a pattern that bind a variable, in order.
variablesOf :: Pattern -> [Variable]
variablesOf p = case p.form of
  Wild -> []
  Var v -> [v]
  As v x -> v : variablesOf x
  Tagged x qs -> variablesOf x ++ concatMap (concatMap variablesOf . (.fields)) qs
  ListOf xs -> concatMap variablesOf xs
  Cons x xs -> variablesOf x ++ variablesOf xs
  TupleOf a b cs -> concatMap variablesOf (a : b : cs)
  UnitOf -> []
  AnnotatedBy x a -> variablesOf x ++ annotated a
  NodeOf _ xs -> concatMap variablesOf xs
  LitOf _ -> []
  ConOf _ xs -> concatMap variablesOf xs
  where
    annotated a = case a of
      TypeVar v -> [v]
      TypeWild -> []

-- * Printing

-- | A pattern, for tests and debugging.
pprPattern :: Pattern -> SDoc
pprPattern p = case p.form of
  Wild -> char '_'
  Var v -> pprPrefixOcc (unLoc v.name)
  As v x -> pprPrefixOcc (unLoc v.name) <> char '@' <> operand x
  Tagged x qs -> hsep (operand x : concatMap (\q -> [text ":@", piece q]) (toList qs))
  ListOf xs -> brackets (commas xs)
  Cons x xs -> operand x <+> char ':' <+> pprPattern xs
  TupleOf a b cs -> parens (commas (a : b : cs))
  UnitOf -> text "()"
  AnnotatedBy x a -> parens (pprPattern x <+> text "::" <+> annotation' a)
  NodeOf tg xs -> hsep (pprPrefixOcc (unLoc tg.written) : map operand xs)
  LitOf l -> (if isNegative l then char '-' else empty) <> ftext l.written
  ConOf c xs -> hsep (pprPrefixOcc c.name : map operand xs)
  where
    commas xs = hsep (punctuate comma (map pprPattern xs))
    piece q = hsep (pprPrefixOcc (unLoc q.tag.written) : map operand q.fields)
    annotation' a = case a of
      TypeVar v -> pprPrefixOcc (unLoc v.name)
      TypeWild -> char '_'

-- | A pattern where a part goes: in parentheses unless atomic.
operand :: Pattern -> SDoc
operand p
  | atomic = pprPattern p
  | otherwise = parens (pprPattern p)
  where
    atomic = case p.form of
      Wild -> True
      Var _ -> True
      As _ _ -> True
      ListOf _ -> True
      TupleOf {} -> True
      UnitOf -> True
      AnnotatedBy _ _ -> True
      LitOf l -> not (isNegative l)
      NodeOf _ [] -> True
      ConOf _ [] -> True
      _ -> False

-- * Internal

-- | The variables by spelling, and an error for each place whose sort
-- differs from the first.
collectVariables :: [Variable] -> (Map LexicalFastString Variable, [Diagnostic])
collectVariables = foldl' step (Map.empty, [])
  where
    step (seen, ds) v = case Map.lookup (spelling v) seen of
      Nothing -> (Map.insert (spelling v) v seen, ds)
      Just first
        | first.sort == v.sort -> (seen, ds)
        | otherwise -> (seen, ds ++ [twoSorts first v])
    twoSorts first second =
      SortMismatch
        MkSortMismatch
          { problem =
              TwoSorts
                MkTwoSorts
                  { name = unLoc second.name,
                    first = sortAt first,
                    second = sortAt second
                  }
          }
    sortAt v = SortAt {at = getLocA v.name, sort = Shown (pprSort v.sort)}

-- Helpers for reading

-- | Go on with what was read, if it was.
andThen :: (Monad m) => Reading m a -> (a -> Reading m b) -> Reading m b
andThen (Compose x) f = Compose $ do
  v <- x
  case v of
    Readable a -> getCompose (f a)
    Blocked bs -> pure (Blocked bs)
    Unreadable ds -> pure (Unreadable ds)

reject :: (Applicative m) => Diagnostic -> Reading m a
reject d = Compose (pure (Unreadable (d :| [])))

-- | A pattern of the wrong sort.
mismatch :: (Applicative m) => Env m -> Sort -> LPat GhcPs -> PatternKind -> Reading m a
mismatch env s lp k =
  reject . SortMismatch $
    MkSortMismatch
      { problem =
          Mismatch
            MkMismatch
              { at = getLocA lp,
                place = InPattern,
                expected = Shown (pprSort s),
                found = patternFound k (env.shown lp)
              }
      }

-- | A pattern a macro clause can't have.
notAllowed :: (Applicative m) => Env m -> LPat GhcPs -> Reading m a
notAllowed env lp =
  reject . MalformedMacroHead $
    MkMalformedMacroHead {at = getLocA lp, problem = PatternNotAllowed (env.shown lp)}

-- | A loop word misused.
loopWord :: (Applicative m) => SrcSpan -> LoopWord -> LoopWordUse -> Reading m a
loopWord at w u = reject (ReservedName MkReservedName {at, use = LoopWordMisused w u})

-- | A variable bound at a sort. @each@ and @spread@ can't be.
variable :: (Applicative m) => Sort -> LocatedN RdrName -> Reading m Variable
variable s n = case lowerLoopWord (unLoc n) of
  Just w -> loopWord (getLocA n) w LoopBound
  Nothing -> pure Variable {name = n, sort = s}

lowerLoopWord :: RdrName -> Maybe LoopWord
lowerLoopWord r = case r of
  Unqual o -> case occNameString o of
    "each" -> Just Each
    "spread" -> Just Spread
    _ -> Nothing
  _ -> Nothing

upperLoopWord :: RdrName -> Maybe LoopWord
upperLoopWord r = case r of
  Unqual o -> case occNameString o of
    "Each" -> Just EachCon
    "Spread" -> Just SpreadCon
    _ -> Nothing
  _ -> Nothing

-- | Drop parentheses.
stripParPat :: LPat GhcPs -> LPat GhcPs
stripParPat lp = case unLoc lp of
  ParPat _ inner -> stripParPat inner
  _ -> lp

-- | The pattern a message shows: without parentheses, but with those
-- around a form that needs them, like @(p :: t)@.
shownPat :: LPat GhcPs -> LPat GhcPs
shownPat lp = case unLoc lp of
  ParPat _ inner
    | needsParens (unLoc (stripParPat inner)) -> deepest lp
    | otherwise -> shownPat inner
  _ -> lp
  where
    deepest x = case unLoc x of
      ParPat _ inner | ParPat {} <- unLoc inner -> deepest inner
      _ -> x
    needsParens p = case p of
      SigPat {} -> True
      ViewPat {} -> True
      EmbTyPat {} -> True
      _ -> False

isExact :: Name -> RdrName -> Bool
isExact n r = case r of
  Exact m -> m == n
  _ -> False

-- | Whether a name can be a tag: a constructor name, plain or
-- qualified.
isTagName :: RdrName -> Bool
isTagName r = case r of
  Unqual o -> isLexCon (occNameFS o)
  Qual _ o -> isLexCon (occNameFS o)
  _ -> False

-- | The sorts of the elements and of the list, where a list pattern can
-- stand.
listSorts :: Sort -> Maybe (Sort, Sort)
listSorts s = case s of
  Sort.List e -> Just (e, s)
  Sort.Leaf ExprSort -> Just (s, Sort.List s)
  Sort.Leaf TySort -> Just (s, Sort.List s)
  _ -> Nothing

-- | Whether a sort takes tests: literals and constructors as written.
-- A list, tuple, unit or @::@ pattern at such a sort is a test too.
isTestSort :: Sort -> Bool
isTestSort s = case s of
  Sort.Leaf ExprSort -> True
  Sort.Leaf TySort -> True
  _ -> False

-- The reader

-- | Read a pattern against a sort. See Note [Reading heads].
pat :: (Monad m) => Env m -> Sort -> LPat GhcPs -> Reading m Pattern
pat env s lp = case unLoc p of
  WildPat _ -> done Wild
  VarPat _ n -> mk . Var <$> variable s n
  AsPat _ n inner -> (\v x -> mk (As v x)) <$> variable s n <*> pat env s inner
  ConPat {pat_con = n, pat_args = args} -> case conPatArgs args of
    InfixArgs _ _ -> chain env s lp shownP (flatten p)
    PrefixArgs ps -> prefix env s lp shownP n ps
    RecordArgs -> notAllowed env shownP
    TypeArgs -> notAllowed env shownP
  ListPat _ ps -> case listSorts s of
    Just (e, _) -> mk . ListOf <$> traverse (pat env e) ps
    Nothing -> mismatch env s shownP ListPattern
  TuplePat _ ps Boxed -> case (s, ps) of
    (Sort.Tuple x y zs, a : b : cs)
      | length zs == length cs ->
          (\i j ks -> mk (TupleOf i j ks))
            <$> pat env x a
            <*> pat env y b
            <*> sequenceA (zipWith (pat env) zs cs)
    (_, a : b : cs)
      | isTestSort s ->
          (\i j ks -> mk (TupleOf i j ks))
            <$> pat env s a
            <*> pat env s b
            <*> traverse (pat env s) cs
    _ -> mismatch env s shownP TuplePattern
  SigPat _ inner HsPS {hsps_body = t} -> case s of
    Sort.Annotated s1 s2 -> annotatedAt s1 s2 inner t
    _ | isTestSort s -> annotatedAt s (Sort.Leaf TySort) inner t
    _ -> mismatch env s shownP AnnotatedPattern
  LitPat _ l -> case literal l of
    Nothing -> notAllowed env shownP
    Just x -> case (x.value, s) of
      (StringLit _, Sort.Leaf StrSort) -> done (LitOf x)
      _ | isTestSort s -> done (LitOf x)
      _ -> mismatch env s shownP LiteralPattern
  NPat _ (L _ ol) neg _ -> case signed neg (overLiteral ol) of
    Nothing -> notAllowed env shownP
    Just x
      | isTestSort s -> done (LitOf x)
      | otherwise -> mismatch env s shownP LiteralPattern
  _ -> notAllowed env shownP
  where
    p = stripParPat lp
    shownP = shownPat lp
    mk f = Pattern {at = getLocA lp, sort = s, form = f}
    done = pure . mk
    annotatedAt s1 s2 inner t =
      (\x a -> mk (AnnotatedBy x a)) <$> pat env s1 inner <*> annotation s2 t
    -- (-1) is a positive literal and a negation.
    signed neg l = case neg of
      Nothing -> Just l
      Just _ -> negated l

-- | The right side of @::@ in a pattern.
annotation :: (Applicative m) => Sort -> LHsType GhcPs -> Reading m Annotation
annotation s t = case unLoc (stripParTy t) of
  HsTyVar _ NotPromoted n
    | Unqual o <- unLoc n, isTvOcc o -> TypeVar <$> variable s n
  HsWildCardTy _ -> pure TypeWild
  _ -> reject (SortMismatch MkSortMismatch {problem = AnnotationNotAVariable (getLocA t)})
  where
    stripParTy x = case unLoc x of
      HsParTy _ inner -> stripParTy inner
      _ -> x

-- | A constructor applied in prefix form, or alone.
prefix ::
  (Monad m) =>
  Env m ->
  Sort ->
  LPat GhcPs ->
  LPat GhcPs ->
  LocatedN RdrName ->
  [LPat GhcPs] ->
  Reading m Pattern
prefix env s lp shownP n ps
  | Just w <- upperLoopWord (unLoc n) = case (s, ps) of
      (Sort.Leaf ConSort, []) -> loopWord at w LoopBound
      (Sort.Shape _, _) -> loopWord at w LoopAsTag
      _ -> loopWord at w LoopAsName
  | null ps,
    isExact nilDataConName (unLoc n) = case listSorts s of
      Just _ -> done (ListOf [])
      Nothing -> wrong ListPattern
  | null ps,
    isExact (dataConName unitDataCon) (unLoc n) = case s of
      Sort.Unit -> done UnitOf
      _ | isTestSort s -> done UnitOf
      _ -> wrong UnitPattern
  | otherwise = case s of
      Sort.Leaf ConSort -> case (unLoc n, ps) of
        (Unqual o, [])
          | isLexConId (occNameFS o) -> done (Var Variable {name = n, sort = s})
        (Qual _ _, []) -> wrong QualifiedName
        _ -> wrong ConstructorPattern
      Sort.Shape e | isTagName (unLoc n) -> shapeTag env lp n e ps
      _
        | isTestSort s ->
            mk . ConOf (identifier env n) <$> traverse (pat env s) ps
      _ -> wrong ConstructorPattern
  where
    at = getLocA n
    mk f = Pattern {at = getLocA lp, sort = s, form = f}
    done = pure . mk
    wrong = mismatch env s shownP

identifier :: Env m -> LocatedN RdrName -> Identifier
identifier env n =
  Identifier {name = unLoc n, at = getLocA n, writtenIn = env.here, referent = Nothing}

-- | A tag at a shape: one of the shape's constructors.
shapeTag ::
  (Monad m) =>
  Env m ->
  LPat GhcPs ->
  LocatedN RdrName ->
  Entity ->
  [LPat GhcPs] ->
  Reading m Pattern
shapeTag env lp n e ps =
  env.lookups.constructor n `lookupThen` \l -> case l of
    IsTag c t ->
      Compose (env.lookups.shape n e) `andThen` \decl ->
        case find (\tg -> tg.name == c) decl.tags of
          Just tg ->
            (\fs -> mk (NodeOf TagRef {written = n, constructor = c, shape = t} fs))
              <$> fieldsOf env n tg ps
          Nothing -> mismatch env (Sort.Shape e) (shownPat lp) ConstructorPattern
    other -> badTag n other
  where
    mk f = Pattern {at = getLocA lp, sort = Sort.Shape e, form = f}

-- | Go on with a lookup's answer.
lookupThen :: (Monad m) => m TagLookup -> (TagLookup -> Reading m b) -> Reading m b
lookupThen x f = Compose (x >>= getCompose . f)

-- | A tag that is not a constructor of a shape: why.
badTag :: (Applicative m) => LocatedN RdrName -> TagLookup -> Reading m a
badTag n l = case l of
  IsTag _ _ -> reject (unknown TagNotFound)
  TagRejected reason -> reject (unknown reason)
  TagAmbiguous e es ->
    reject . AmbiguousTag $
      MkAmbiguousTag
        { at = getLocA n,
          tag = unLoc n,
          candidates = Alternatives (toGlobal e) (fmap toGlobal es)
        }
  TagBadShape ds -> Compose (pure (Unreadable ds))
  where
    unknown reason = UnknownTag MkUnknownTag {at = getLocA n, tag = unLoc n, reason}

-- | The fields of a tag, read against their sorts.
fieldsOf ::
  (Monad m) => Env m -> LocatedN RdrName -> Tag -> [LPat GhcPs] -> Reading m [Pattern]
fieldsOf env n tg ps
  | length tg.fields == length ps = sequenceA (zipWith (pat env) tg.fields ps)
  | otherwise =
      reject . SortMismatch $
        MkSortMismatch
          { problem =
              WrongFieldCount
                MkWrongFieldCount
                  { at = getLocA n,
                    tag = unLoc n,
                    declared = length tg.fields,
                    given = length ps
                  }
          }

-- Chains

-- | An operator of a chain and the operand after it.
data Link = Link {operator :: RdrName, operand :: LPat GhcPs}

-- | A chain of infix constructors: the first operand, then each
-- operator with the operand after it.
data Chain = Chain {first :: LPat GhcPs, links :: [Link]}

-- | A pattern as a chain. Never through parentheses.
flatten :: LPat GhcPs -> Chain
flatten lp = case unLoc lp of
  ConPat {pat_con = L _ op, pat_args = args}
    | InfixArgs a b <- conPatArgs args ->
        let left = flatten a
            right = flatten b
            link = Link {operator = op, operand = right.first}
         in Chain {first = left.first, links = left.links ++ [link] ++ right.links}
  _ -> Chain {first = lp, links = []}

isCons :: RdrName -> Bool
isCons = isExact consDataConName

-- | Only an unqualified @:\@@ is metadata.
isMetadata :: RdrName -> Bool
isMetadata r = case r of
  Unqual o -> occNameString o == ":@"
  _ -> False

-- | Read a chain. See Note [Reading heads].
chain ::
  (Monad m) =>
  Env m ->
  Sort ->
  LPat GhcPs ->
  LPat GhcPs ->
  Chain ->
  Reading m Pattern
chain env s lp shownP Chain {first = x, links}
  | all isCons ops = case listSorts s of
      Just (e, l) ->
        (\c -> Pattern {at, sort = s, form = c.form})
          <$> consChain env e l (x :| map (.operand) links)
      Nothing -> mismatch env s shownP ListPattern
  | all isMetadata ops,
    l : ls <- links =
      (\base ps -> Pattern {at, sort = s, form = merge base ps})
        <$> pat env s x
        <*> traverse piecePattern (l :| ls)
  | any isMetadata ops,
    op : _ <- filter (not . isMetadata) ops =
      reject . MalformedMetadata $
        MkMalformedMetadata {at = getLocA (stripParPat lp), problem = MixedOperator op}
  | otherwise = notAllowed env shownP
  where
    at = getLocA lp
    ops = map (.operator) links
    merge base ps = case base.form of
      Tagged inner earlier -> Tagged inner (NonEmpty.append earlier ps)
      _ -> Tagged base ps
    piecePattern link = case tagUse (stripParPat link.operand) of
      Nothing ->
        reject . MalformedMetadata $
          MkMalformedMetadata {at = getLocA link.operand, problem = NotATag}
      Just u -> metadataTag env u.name u.fields

-- | The elements of a @:@ chain, then its tail: right-associated.
consChain ::
  (Monad m) => Env m -> Sort -> Sort -> NonEmpty (LPat GhcPs) -> Reading m Pattern
consChain env e l operands = case operands of
  t :| [] -> pat env l t
  o :| (o' : os) ->
    (\h rest -> Pattern {at = spanOf operands, sort = l, form = Cons h rest})
      <$> pat env e o
      <*> consChain env e l (o' :| os)
  where
    spanOf xs = foldr1 combineSrcSpans (fmap getLocA xs)

-- | A tag and its fields, as written.
data TagUse = TagUse {name :: LocatedN RdrName, fields :: [LPat GhcPs]}

-- | A tag after @:\@@ and its fields, if the operand is one.
tagUse :: LPat GhcPs -> Maybe TagUse
tagUse lp = case unLoc lp of
  ConPat {pat_con = n, pat_args = args}
    | isTagName (unLoc n),
      PrefixArgs ps <- conPatArgs args ->
        Just TagUse {name = n, fields = ps}
  _ -> Nothing

-- | A piece of metadata: the tag, looked up in full, and its fields.
metadataTag ::
  (Monad m) => Env m -> LocatedN RdrName -> [LPat GhcPs] -> Reading m PiecePattern
metadataTag env n ps
  | Just w <- upperLoopWord (unLoc n) = loopWord (getLocA n) w LoopAsTag
  | otherwise =
      env.lookups.tag n `lookupThen` \l -> case l of
        IsTag c t ->
          Compose (env.lookups.shape n t) `andThen` \decl ->
            case find (\tg -> tg.name == c) decl.tags of
              Just tg ->
                PiecePattern TagRef {written = n, constructor = c, shape = t}
                  <$> fieldsOf env n tg ps
              Nothing -> badTag n l
        other -> badTag n other
