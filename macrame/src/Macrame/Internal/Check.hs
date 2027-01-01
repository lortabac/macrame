-- | Checking terms against sorts: the bodies of macro clauses and the
-- uses of macros. Tags and macro names are looked up through functions
-- given by the caller, so checking is pure in any 'Monad'.
--
-- See Note [Checking sorts].
module Macrame.Internal.Check
  ( -- * Types
    Env (..),
    MacroLookup (..),
    TypeLookup (..),
    TypeVerdict (..),
    TypeResolution (..),
    UsePlace (..),

    -- * Checking
    checkTerm,
    checkBody,
    checkUse,
    typeVerdict,
  )
where

import Data.Data (Data)
import Data.Foldable (traverse_)
import Data.Functor.Compose (Compose (..))
import Data.List (find, sortBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Hs (ExprLStmt, GhcPs, LHsExpr, StmtLR (..))
import GHC.Parser.Annotation (LocatedN, getLocA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (OccName, mkTyVarOccFS, occNameFS, occNameString)
import GHC.Types.Name.Reader (RdrName, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    leftmost_smallest,
    unLoc,
  )
import GHC.Unit.Module (Module, moduleName)
import GHC.Utils.Lexeme (isLexConId, isLexVarId)
import GHC.Utils.Outputable (SDoc, ppr, pprPrefixOcc, text)
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Clause (keywordOf, spellingsInside, spellingsOutsideLoopLets)
import Macrame.Internal.Description (constrEntity)
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    AmbiguousMacro (..),
    AmbiguousSort (..),
    AmbiguousType (..),
    Argument (..),
    Binders (..),
    BindingProblem (..),
    BoundTwice (..),
    DeclsVariable (..),
    Diagnostic (..),
    EachProblem (..),
    MalformedEach (..),
    MalformedNameBinding (..),
    MalformedSpread (..),
    Mismatch (..),
    NotLocalReason (..),
    NotLocalType (..),
    ParameterKind (..),
    PassedMacroHasSortVariables (..),
    Place (..),
    Reported (..),
    Shown (..),
    SortMismatch (..),
    SortProblem (..),
    SpreadProblem (..),
    TermKind (..),
    UnknownMacro (..),
    UnknownPlace (..),
    UnknownReason (..),
    UnknownType (..),
    UnknownTypeReason,
    UnsupportedDeclaration (..),
    UnsupportedFeature,
    UnusedMacroParameter (..),
    WrongFieldCount (..),
    WrongNumberOfArguments (..),
  )
import Macrame.Internal.NameBinding (NameBinding (..), nameBindings)
import Macrame.Internal.Names
  ( ClauseNames (..),
    Placeholder (..),
    Scope (..),
    ScopeVariable (..),
    namesUsed,
    readLetBindings,
    scopeVariables,
  )
import Macrame.Internal.Pattern
  ( Lookups (..),
    Reading,
    andThen,
    badTag,
    lookupThen,
    readPattern,
    reject,
    variablesOf,
  )
import Macrame.Internal.Pattern qualified as Pattern
import Macrame.Internal.Reader
  ( Got (..),
    TagLookup (..),
    Variables,
    boundSort,
    isTagName,
    readBodyExpr,
    readRepeated,
    toData,
  )
import Macrame.Internal.Report (anyList, listNotFresh, sortsOr, termFound)
import Macrame.Internal.Resolve (Resolved)
import Macrame.Internal.Scope (Entity, toGlobal)
import Macrame.Internal.Signature (BlockReason (..), Blocker (..), Verdict (..))
import Macrame.Internal.Sort
  ( Fixed (..),
    Leaf (..),
    MacroSort (..),
    Match (..),
    Result (..),
    Sort (Leaf, Macro, Shape, Variable),
    SortVariable (..),
    Tag (..),
    freshListSort,
    freshNameSort,
    hasVariables,
    macroHasVariables,
    macroVariables,
    matchResult,
    matchSort,
    pprResult,
    pprSort,
    substitute,
    substituteMacro,
  )
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Term
  ( Bound (..),
    Code,
    Elements (..),
    Hole (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Loop (..),
    LoopSyntax (..),
    Node (..),
    Pattern (..),
    Piece (..),
    Qualifier (..),
    RepeatedSyntax (..),
    SiteKind (..),
    Sorted (..),
    Syntax (..),
    TagRef (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    pprTerm,
    spelling,
    useWithArguments,
    useWithMacro,
    withHoles,
  )
import Macrame.Internal.Term qualified as Term

{- Note [Checking sorts]

A term is checked against a sort. A body is checked against the result
of its macro, an argument of a use against its parameter.

Structure: what each sort takes.

- a list sort: a list, or a ':' chain whose tail has the list sort;
- a tuple sort: a tuple of that size; () takes ();
- S1 ::: S2: an annotated term;
- a shape: one of its tags, applied to its fields;
- Var and Con: a name of that case;
- Str: a string;
- Macro (...): the name of a macro of that sort.

A head variable of the same sort, or a use whose result is that sort,
fits there too. So does a placeholder: it is a variable of sort Var,
Con or Str, or [Local] for a fresh list, and only messages tell the two
apart. Anything else is a mismatch. Only the operand of a Spread in a
pattern, the list of a generator and the list of a spread in an
expression take a [Local]. A sort variable of the clause is a sort like
any other: only a head variable or a use of that sort fits it. See
Note [Sort variables].

Code: at Expr and Ty, a term is code. How it may look depends on how it
was written. In an expression, Expr takes any term (type (..) too) and
Ty only a name, a hole or type (..). In a type, Ty takes any term and
Expr only a name, a literal or a hole.

Holes: in code, a head variable or a use is a hole. What it may have
depends on where it stands:

- an expression: Expr, Var, Con or Str, or Local, a fresh name;
- a type: Ty, Var or Con;
- a binder or an operator: Var, or Con for an uppercase name;
- a pattern variable: Var or Str;
- the operand of a Spread in a pattern: [Local], a fresh list;
- a line of declarations: Decls, from a use.

A head variable or a use alone at Expr or Ty is an expression or a
type hole, by the sort. Other terms at an expression or type site (a
':@' chain) are code.

Uses: the name must be a macro, then the number of arguments must be
right (else nothing more is checked), then each argument is checked
against its parameter, and the result against where the use stands.
A use named macro or expand is reported by the walk. A use named by a
macro with errors of its own is taken as it is, arguments included. A
use named by a head variable is checked against the variable's sort,
which must be Macro (...).

Metadata: the fields of each piece are checked against the tag's
fields. Metadata never changes the sort of a term.

Spreads: where the elements are code, xs in spread xs can have any list
sort whose elements a hole there takes: [Expr], [Var], [Con], [Str] or
[Local] for expressions, [Ty], [Var] or [Con] for types. That holds in
code and in a list read against [Expr] or [Ty]. There, a list written
out or a comprehension is read against [Expr] or [Ty], and a ':' chain
by its tail, as in a generator. Here too a chain can't end in a fresh
list. A list read against any other [S] takes exactly [S]. The tail of a
chain that is not under a spread takes exactly the sort of its list. The
list keeps its sort: this is not a conversion. A spread of record fields
takes only a [Field], and one of constructors only a [Constr]. A spread
as a part of a tuple read against a tuple sort, or as a field of a tag
or of a piece of metadata, is MalformedSpread: those are structures, not
code. It is reported before the size or the number of fields.

descOf: a name written as its argument is looked up as a type, which
must be a data type of this module that descOf can describe. It
becomes the name's referent. A head variable or placeholder is a
Bound, not a name: it is not looked up. Neither is a name in a clause
of another module. Those are resolved during expansion: see
Note [Expansion] in "Macrame.Internal.Expand".

Loops: the qualifiers are checked left to right, each in the scope the
ones before it make. Then the repeated code is read and checked.

- A generator's list gives the sort of the elements: a head variable or
  a use by its sort, a ':' chain by its tail, anything else (a list
  written out, a comprehension) is read against [Expr]. A chain can't
  end in a fresh list.
- The pattern is read against that sort. It must not fail, and its
  variables can't be spelled like anything in scope.
- A let reads name bindings.
- A loop variable or placeholder that nothing after it spells is
  unused.
- The element of a comprehension is checked against the sort of the
  elements (Expr in code). The other forms are code.
- A use taken as it is, as a generator's list, leaves the loop as it
  is, with no message.

A name that refers to a suspended macro blocks the check: nothing is
reported. Mismatches are reported where the term is, with the place it
inherits (an argument, a body). One binder can give two holes (a
function's name and its equation's): the same mismatch at the same
name is reported once.
-}

-- * Checking

-- | What a name turned out to be, where a macro is needed.
data MacroLookup
  = -- | A macro, and what it refers to.
    IsMacro Entity MacroSort
  | MacroNotInScope
  | MacroAmbiguous Entity (NonEmpty Entity)
  | -- | A value that is not a macro.
    NotMacro
  | -- | A suspended macro.
    MacroHeld OccName
  | -- | A macro with errors of its own, reported elsewhere.
    MacroSkipped
  | -- | A macro that reaches the module only through
    -- @{-# SOURCE #-}@ imports.
    ThroughSource
  | -- | A macro of a module that has no macro table.
    NoTableIn Module
  | -- | An imported macro whose signature the plugin can't read, and
    -- why.
    MacroUnreadable UnknownReason

-- | What the name after descOf turned out to be.
data TypeLookup
  = -- | Resolved in this module.
    TypeNamed TypeVerdict
  | -- | Decided during expansion: a clause of another module.
    TypeDeferred

-- | What a type name resolved in this module names.
data TypeVerdict
  = -- | A data or newtype of this module that descOf can describe.
    IsLocalType Entity
  | TypeNotFound UnknownTypeReason
  | TypeAmbiguous Entity (NonEmpty Entity)
  | -- | A type of another module, imported here.
    TypeNotLocal Entity
  | -- | A local declaration descOf can't describe: where it is, and why.
    TypeUnsupported SrcSpan UnsupportedFeature

-- | A type name resolved for descOf: what it names, and the answer, to
-- compare with GHC.
data TypeResolution = TypeResolution {verdict :: TypeVerdict, resolved :: Resolved}

-- | What checking needs from outside.
data Env m = Env
  { -- | Tag, constructor and shape lookups. The tag lookup serves the
    -- code of loops, read here, and their generator patterns.
    lookups :: Lookups m,
    -- | Look a macro name up.
    macro :: LocatedN RdrName -> m MacroLookup,
    -- | Look up the type named after descOf.
    typeName :: LocatedN RdrName -> m TypeLookup,
    -- | What is in scope: head variables, loop variables, placeholders.
    scope :: Scope,
    -- | The module the clause is written in.
    here :: Module,
    -- | Whether a generator pattern can fail on an element of its list.
    fallible :: Pattern -> m Bool,
    -- | Report a loop variable or a placeholder of a loop that is not
    -- used.
    unused :: UnusedMacroParameter -> m (),
    -- | Spans of names that refer to a local binder of the body. Such
    -- a name is accepted only at @Expr@.
    localNames :: Set RealSrcSpan,
    -- | A term for a message: its source, or else its printed form.
    shown :: SrcSpan -> SDoc -> Shown
  }

-- | Where an outermost use stands.
data UsePlace = UseInExpression | UseInType | UseAsLine

-- | Check a term against a sort.
checkTerm ::
  (Monad m) => Env m -> WrittenAs -> Place -> Sort -> Term -> m (Verdict Term)
checkTerm env w p s t =
  once <$> getCompose (sorted env here s t)
  where
    here = Where {place = p, writtenAs = w, argument = Nothing}

-- | Check the body of a clause of a macro against its result.
checkBody ::
  (Monad m) => Env m -> WrittenAs -> RdrName -> Result -> Term -> m (Verdict Sorted)
checkBody env w name r t = once <$> getCompose (Sorted r <$> checked)
  where
    here = Where {place = InClauseBody name, writtenAs = w, argument = Nothing}
    checked = case r of
      Returns s -> sorted env here s t
      ReturnsDecls -> case t.node of
        Code c | DeclsSyntax _ <- c.syntax, null t.metadata -> holes env here c t
        _ -> mismatch env here.place (Shown (pprResult r)) (byWriting w) t

-- | Check an outermost use, and its result against where it stands.
checkUse :: (Monad m) => Env m -> UsePlace -> Term -> m (Verdict Sorted)
checkUse env p t = once <$> getCompose checked
  where
    (k, w, fallback) = case p of
      UseInExpression -> (ExprHole, AsExpression, Returns (Leaf ExprSort))
      UseInType -> (TypeHole, AsType, Returns (Leaf TySort))
      UseAsLine -> (LineHole, AsExpression, ReturnsDecls)
    here = Where {place = InTerm, writtenAs = w, argument = Nothing}
    checked = case t.node of
      Use u ->
        (\r -> Sorted (maybe fallback (.result) r.sort) r.term)
          <$> use env t u (holeResult env k t u)
      _ -> Sorted fallback <$> hole env here k t

-- * Internal

-- | Where a term is checked.
data Where = Where
  { place :: Place,
    writtenAs :: WrittenAs,
    -- | Set when the term is a whole argument of a use.
    argument :: Maybe Argument
  }

-- | The same place, for a part of the term.
part :: Where -> Where
part w = w {argument = Nothing}

-- | In the list of a spread, written this way.
inSpreadList :: WrittenAs -> Where
inSpreadList w = Where {place = InSpreadList, writtenAs = w, argument = Nothing}

-- | The kinds of hole. See Note [Checking sorts].
data HoleKind = ExprHole | TypeHole | VarHole | ConHole | PatternHole | LineHole

-- | The sorts a hole takes. A line takes only Decls.
holeSorts :: HoleKind -> [Sort]
holeSorts k = map Leaf $ case k of
  ExprHole -> [ExprSort, VarSort, ConSort, StrSort, LocalSort]
  TypeHole -> [TySort, VarSort, ConSort]
  VarHole -> [VarSort]
  ConHole -> [ConSort]
  PatternHole -> [VarSort, StrSort]
  LineHole -> []

-- | The expected line of a mismatch at a hole.
holeExpected :: HoleKind -> Shown
holeExpected = expectedOf holeSorts

-- | The sorts a hole takes from a use. No macro returns @Local@.
resultSorts :: HoleKind -> [Sort]
resultSorts = filter (/= freshNameSort) . holeSorts

-- | The @expected:@ line for a use at a hole.
resultExpected :: HoleKind -> Shown
resultExpected = expectedOf resultSorts

-- | The @expected:@ line for these sorts. A line of declarations takes
-- only Decls.
expectedOf :: (HoleKind -> [Sort]) -> HoleKind -> Shown
expectedOf sorts k = case k of
  LineHole -> Shown (pprResult ReturnsDecls)
  _ -> sortsOr (sorts k)

-- | Whether a hole takes a use with this result.
holeTakes :: HoleKind -> Result -> Bool
holeTakes k r = case r of
  ReturnsDecls | LineHole <- k -> True
  ReturnsDecls -> False
  Returns s -> s `elem` resultSorts k

-- | The kind of a term of the wrong sort, by how it was written.
byWriting :: WrittenAs -> TermKind
byWriting w = case w of
  AsExpression -> ExpressionTerm
  AsType -> TypeTerm

-- | A sort for a message.
sortShown :: Sort -> Shown
sortShown = Shown . pprSort

-- | What a head variable or a placeholder is, with its sort.
boundTerm :: Env m -> RdrName -> Sort -> TermKind
boundTerm env n s
  | Map.member (LexicalFastString (occNameFS (rdrNameOcc n))) env.scope.placeholders =
      PlaceholderTerm (sortShown s)
  | otherwise = VariableTerm (sortShown s)

-- | What a use is, by its result.
useTerm :: Result -> TermKind
useTerm = UseTerm . Shown . pprResult

-- | Report each mismatch at a name once. See Note [Checking sorts].
once :: Verdict a -> Verdict a
once v = case v of
  Unreadable ds -> Unreadable (NonEmpty.nubBy sameName ds)
  _ -> v
  where
    sameName a b = case (a, b) of
      (SortMismatch x, SortMismatch y)
        | Mismatch m <- x.problem,
          Mismatch n <- y.problem,
          ForName p <- m.place,
          ForName q <- n.place ->
            m.at == n.at && p == q
      _ -> False

-- | A term of the wrong sort, reported where it is.
mismatch ::
  (Applicative m) => Env m -> Place -> Shown -> TermKind -> Term -> Reading m a
mismatch env p e k t = mismatchAt p e k t.at (env.shown t.at (pprTerm t))

-- | Something of the wrong sort, reported at a span, with its text.
mismatchAt ::
  (Applicative m) => Place -> Shown -> TermKind -> SrcSpan -> Shown -> Reading m a
mismatchAt p e k at written =
  reject . SortMismatch $
    MkSortMismatch
      { problem =
          Mismatch
            MkMismatch {at, place = p, expected = e, found = termFound k written}
      }

-- | A term against a sort: its metadata, then the term.
sorted :: (Monad m) => Env m -> Where -> Sort -> Term -> Reading m Term
sorted env w s t =
  (\ps r -> r {metadata = r.metadata ++ ps})
    <$> traverse (piece env (part w)) t.metadata
    <*> bare env w s t {metadata = []}

-- | A piece of metadata: its fields against the tag's.
piece :: (Monad m) => Env m -> Where -> Piece -> Reading m Piece
piece env w p =
  Compose (env.lookups.shape p.tag.written p.tag.shape) `andThen` \decl ->
    case find (\tg -> tg.name == p.tag.constructor) decl.tags of
      Just tg -> Piece p.tag <$> fields env w p.tag.written tg p.fields
      Nothing -> badTag p.tag.written (IsTag p.tag.constructor p.tag.shape)

-- | The fields of a tag against their sorts.
fields ::
  (Monad m) => Env m -> Where -> LocatedN RdrName -> Tag -> [Term] -> Reading m [Term]
fields env w n tg ts
  | Just x <- find isSpreading ts = inStructure x
  | length tg.fields == length ts = sequenceA (zipWith (sorted env w) tg.fields ts)
  | otherwise =
      reject . SortMismatch $
        MkSortMismatch
          { problem =
              WrongFieldCount
                MkWrongFieldCount
                  { at = getLocA n,
                    tag = unLoc n,
                    declared = length tg.fields,
                    given = length ts
                  }
          }

-- | A term with no metadata against a sort.
bare :: (Monad m) => Env m -> Where -> Sort -> Term -> Reading m Term
bare env w s t = case (s, t.node) of
  -- A local binder is an Expr, whatever its name could mean.
  (_, Ident i)
    | localBinder env i,
      s /= Leaf ExprSort ->
        mismatch env w.place expected LocalBinderTerm t
  -- The reader makes a spread only as a part of a list, a tuple or an
  -- application. Code and lists take theirs before they get here: this
  -- one is a part of a structure.
  (_, Spreading _) -> inStructure t
  (Leaf ExprSort, _) -> codeAt env w ExprCode t
  (Leaf TySort, _) -> codeAt env w TyCode t
  (_, Bound b)
    | b.sort == s -> pure t
    | otherwise -> mismatch env w.place expected (boundTerm env (unLoc b.name) b.sort) t
  (_, Use u) -> (.term) <$> use env t u (useResult env s t u)
  _ -> structure env w s t
  where
    expected = sortShown s

-- | A spread as a part of a structure. See Note [Checking sorts].
inStructure :: (Applicative m) => Term -> Reading m a
inStructure t =
  reject (MalformedSpread MkMalformedSpread {at = t.at, problem = InStructure})

-- | Whether a term is a spread.
isSpreading :: Term -> Bool
isSpreading t = case t.node of
  Spreading _ -> True
  _ -> False

-- | The first spread among the parts of a tuple read against a tuple
-- sort, whatever its size.
tupleSpread :: Sort -> Term -> Maybe Term
tupleSpread s t = case (s, t.node) of
  (Sort.Tuple {}, Tuple a b cs) -> find isSpreading (a : b : cs)
  _ -> Nothing

-- | The result of a use, at a sort.
useResult :: (Applicative m) => Env m -> Sort -> Term -> Use -> MacroSort -> Reading m ()
useResult env s t u m = case m.result of
  Returns r | r == s -> pure ()
  r -> mismatch env (InResult u.macro.name) (sortShown s) (useTerm r) t

-- | The result of a use, at a hole.
holeResult ::
  (Applicative m) => Env m -> HoleKind -> Term -> Use -> MacroSort -> Reading m ()
holeResult env k t u m
  | holeTakes k m.result = pure ()
  | otherwise =
      mismatch
        env
        (InResult u.macro.name)
        (resultExpected k)
        (useTerm m.result)
        t

-- | A term at a sort that is not code, not a head variable and not a
-- use.
structure :: (Monad m) => Env m -> Where -> Sort -> Term -> Reading m Term
structure env w s t = case (s, t.node) of
  _ | Just x <- tupleSpread s t -> inStructure x
  _ | Just r <- walkParts env parts w s t -> r
  (Sort.Unit, Unit) -> pure t
  (Shape e, _) | Just g <- tagged t -> shapeTag env w' e t g.tag g.fields
  (Leaf VarSort, Ident i) -> case nameForm i.name of
    LowerName -> pure t
    UpperName -> wrong UppercaseName
    SymbolName -> wrong OperatorName
  (Leaf ConSort, Ident i) -> case nameForm i.name of
    UpperName -> pure t
    LowerName -> wrong LowercaseName
    SymbolName -> wrong OperatorName
  (Leaf StrSort, Lit l) | StringLit _ <- l.value -> pure t
  (Macro m, Ident i) -> macroName env w m t i
  _ -> wrong (byWriting w.writtenAs)
  where
    w' = part w
    parts = Parts {after = andThen, one = sorted, spread = listSpread WholeList}
    wrong k = mismatch env w.place (sortShown s) k t

-- | How 'walkParts' checks what it finds.
data Parts m f = Parts
  { -- | A loop's qualifiers, then its element.
    after :: Reading m (Maybe (Opened m)) -> (Maybe (Opened m) -> f Term) -> f Term,
    -- | A part at its sort.
    one :: Env m -> Where -> Sort -> Term -> f Term,
    -- | The list of a spread, at the sort of the list it stands in.
    spread :: Env m -> WrittenAs -> Sort -> Term -> f Term
  }

-- | The parts of a list, a ':' chain, a loop, a tuple or an annotated
-- term, each at its sort; the list of a spread with the check given for
-- it. Nothing for other terms, or a tuple of the wrong size.
--
-- Shared by 'structure' and 'pending', so both read the same parts. A
-- loop's qualifiers are checked with 'Reading', then its element with
-- @one@. @after@ puts the two together in that order.
walkParts ::
  (Monad m, Applicative f) =>
  Env m ->
  Parts m f ->
  Where ->
  Sort ->
  Term ->
  Maybe (f Term)
walkParts env p w s t = case (s, t.node) of
  (Sort.List e, List ts) -> Just ((\ys -> t {node = List ys}) <$> traverse (element e) ts)
  (Sort.List e, ConsChain xs tl) ->
    Just $
      (\ys u -> t {node = ConsChain ys u})
        <$> traverse (p.one env w' e) xs
        <*> p.one env w' s tl
  (Sort.List e, Unchecked l) -> Just (loopTerm env p.after t l (\env' -> p.one env' w' e))
  (Sort.Tuple a b cs, Tuple x y zs)
    | length cs == length zs ->
        Just $
          (\x' y' zs' -> t {node = Tuple x' y' zs'})
            <$> p.one env w' a x
            <*> p.one env w' b y
            <*> sequenceA (zipWith (p.one env w') cs zs)
  (Sort.Annotated s1 s2, Annotated e ty) ->
    Just $
      (\e' ty' -> t {node = Annotated e' ty'})
        <$> p.one env w' s1 e
        <*> p.one env w' {writtenAs = AsType} s2 ty
  _ -> Nothing
  where
    w' = part w
    -- The list of a spread is checked on its own: it need not have the
    -- sort of the whole list.
    element e x = case x.node of
      Spreading y ->
        (\y' -> x {node = Spreading y'}) <$> p.spread env w'.writtenAs s y
      _ -> p.one env w' e x

-- | A tag and its fields, as written.
data Tagged = Tagged {tag :: Identifier, fields :: [Term]}

-- | A tag applied to its fields, as a term.
tagged :: Term -> Maybe Tagged
tagged t = case t.node of
  Ident i | isTagName i.name -> Just Tagged {tag = i, fields = []}
  App f (x :| xs)
    | null f.metadata,
      Ident i <- f.node,
      isTagName i.name ->
        Just Tagged {tag = i, fields = x : xs}
  _ -> Nothing

-- | A use, checked, and the sort of its macro. No sort for a use taken
-- as it is.
data Used = Used {term :: Term, sort :: Maybe MacroSort}

-- | A tag at a shape: one of the shape's tags, with its fields.
shapeTag ::
  (Monad m) => Env m -> Where -> Entity -> Term -> Identifier -> [Term] -> Reading m Term
shapeTag env w e t i fs =
  env.lookups.constructor n `lookupThen` \l -> case l of
    IsTag c ty
      | ty /= e -> wrong
      | otherwise ->
          Compose (env.lookups.shape n e) `andThen` \decl ->
            case find (\tg -> tg.name == c) decl.tags of
              Just tg ->
                (\fs' -> t {node = Node ref fs'}) <$> fields env w n tg fs
                where
                  ref = TagRef {written = n, constructor = c, shape = ty}
              Nothing -> wrong
    other -> badTag n other
  where
    n = toData (L (noAnnSrcSpan i.at) i.name)
    wrong = mismatch env w.place (sortShown (Shape e)) (byWriting w.writtenAs) t

-- | How a name is spelled.
data NameForm = LowerName | UpperName | SymbolName

nameForm :: RdrName -> NameForm
nameForm r
  | isLexConId fs = UpperName
  | isLexVarId fs = LowerName
  | otherwise = SymbolName
  where
    fs = occNameFS (rdrNameOcc r)

-- | A name at @Macro sig@: a macro of that sort.
macroName ::
  (Monad m) => Env m -> Where -> MacroSort -> Term -> Identifier -> Reading m Term
macroName env w sig t i =
  passedName env w sig i `andThen` \found -> case found of
    Nothing -> pure t
    Just (e, m) -> t {node = Ident i {referent = Just e}} <$ passed env t i sig m

-- | Look up a name at @Macro sig@. It must be a macro with no sort
-- variables, and not a local binder of the body. Nothing: a macro taken
-- as it is.
passedName ::
  (Monad m) =>
  Env m ->
  Where ->
  MacroSort ->
  Identifier ->
  Reading m (Maybe (Entity, MacroSort))
passedName env w sig i
  | localBinder env i =
      mismatchAt w.place expected LocalBinderTerm i.at written
  | otherwise = passedMacro env w sig i
  where
    expected = sortShown (Macro sig)
    written = env.shown i.at (pprPrefixOcc i.name)

-- | 'passedName', for a name that is not a local binder.
passedMacro ::
  (Monad m) =>
  Env m ->
  Where ->
  MacroSort ->
  Identifier ->
  Reading m (Maybe (Entity, MacroSort))
passedMacro env w sig i =
  named env place i.at i.name `andThen` \found -> case found of
    Just (_, m)
      | macroHasVariables m ->
          reject . SortMismatch $
            MkSortMismatch
              { problem =
                  PassedMacroHasSortVariables
                    MkPassedMacroHasSortVariables {at = i.at, name = i.name}
              }
    _ -> pure found
  where
    place = maybe (AtSort (sortShown (Macro sig))) AtParameter w.argument

-- | Whether a name belongs to a local binder of the body.
localBinder :: Env m -> Identifier -> Bool
localBinder env i = case i.at of
  RealSrcSpan r _ -> Set.member r env.localNames
  _ -> False

-- | A macro passed by name, of sort @m@, where @Macro sig@ is needed.
passed ::
  (Applicative m) => Env m -> Term -> Identifier -> MacroSort -> MacroSort -> Reading m ()
passed env t i sig m
  | m == sig = pure ()
  | otherwise =
      mismatch
        env
        (PassedByName i.name)
        (sortShown (Macro sig))
        (MacroTerm (sortShown (Macro m)))
        t

-- | Look a macro name up: what it refers to, and its sort. Nothing: a
-- macro taken as it is.
named ::
  (Functor m) =>
  Env m ->
  UnknownPlace ->
  SrcSpan ->
  RdrName ->
  Reading m (Maybe (Entity, MacroSort))
named env place at r = Compose (judge <$> env.macro (L (noAnnSrcSpan at) r))
  where
    unknown reason = Unreadable (UnknownMacro MkUnknownMacro {at, name = r, reason} :| [])
    judge l = case l of
      IsMacro e m -> Readable (Just (e, m))
      MacroSkipped -> Readable Nothing
      MacroNotInScope -> unknown (NotInScope place)
      NotMacro -> unknown NotAMacro
      ThroughSource -> unknown OnlyThroughSource
      NoTableIn m -> unknown (NoTable (moduleName m))
      MacroUnreadable reason -> unknown reason
      MacroAmbiguous e es ->
        Unreadable
          ( AmbiguousMacro
              MkAmbiguousMacro
                { at,
                  name = r,
                  candidates = Alternatives (toGlobal e) (fmap toGlobal es)
                }
              :| []
          )
      MacroHeld o -> Blocked (Blocker (Just at) (InvolvesSuspended o) :| [])

-- | A use: its name, its arguments, then its result with the check
-- given. Also the macro's sort, unless the use is taken as it is.
use ::
  (Monad m) =>
  Env m ->
  Term ->
  Use ->
  (MacroSort -> Reading m ()) ->
  Reading m Used
use env t u result
  | Just _ <- keywordOf name = taken
  | Just s <- boundSort (inScope env) name = case s of
      -- Its variables are the clause's: none to fix.
      Macro m -> applied Nothing [] m
      _ ->
        mismatchAt
          (ForName name)
          (Shown (text "Macro (...)"))
          (boundTerm env name s)
          u.macro.at
          (Shown (ppr name))
  | otherwise =
      named env AfterExpand u.macro.at name `andThen` \found -> case found of
        Nothing -> taken
        Just (e, m) -> applied (Just e) (macroVariables m) m
  where
    name = u.macro.name
    taken = pure Used {term = t, sort = Nothing}
    -- The checker fills in what the name refers to. A head variable
    -- refers to nothing yet: the argument it gets does.
    applied e vs m
      | length m.parameters /= length u.arguments =
          reject . WrongNumberOfArguments $
            MkWrongNumberOfArguments
              { at = t.at,
                macro = name,
                arity = length m.parameters,
                given = length u.arguments
              }
      | null vs =
          (\as -> Used {term = rebuilt as e, sort = Just m})
            <$> ( (sequenceA (zipWith3 checkArg [1 ..] m.parameters u.arguments) <* result m)
                    `andThen` described e
                )
      | otherwise =
          getCompose (sequenceA (zipWith3 laterArg [1 ..] m.parameters u.arguments))
            `andThen` decide t (u' e) m result
    u' e = useWithMacro u.macro {referent = e} u
    rebuilt as e = t {node = Use (useWithArguments as (u' e))}
    checkArg n = sorted env (argAt n)
    laterArg n = pending env (argAt n)
    -- The name written after descOf. See Note [Checking sorts].
    described e as = case as of
      [a] | e == Just descOfEntity, Ident i <- a.node -> (: []) <$> typeNamed env a i
      _ -> pure as
    argAt n =
      let arg = Argument {macro = name, position = n}
       in Where {place = InArgument arg, writtenAs = u.written, argument = Just arg}

-- | The argument of descOf, a name: with the type it names as its
-- referent.
typeNamed :: (Functor m) => Env m -> Term -> Identifier -> Reading m Term
typeNamed env a i = Compose (judge <$> env.typeName (L (noAnnSrcSpan i.at) i.name))
  where
    judge l = case l of
      TypeNamed v ->
        either
          (\k -> Unreadable (k (AtName i.at) :| []))
          (\te -> Readable a {node = Ident i {referent = Just te}})
          (typeVerdict i.name v)
      TypeDeferred -> Readable a

-- | The type a verdict names, or its error, to report where given.
typeVerdict :: RdrName -> TypeVerdict -> Either (Reported -> Diagnostic) Entity
typeVerdict name v = case v of
  IsLocalType te -> Right te
  TypeNotFound reason ->
    Left (\reported -> UnknownType MkUnknownType {reported, name, reason})
  TypeAmbiguous e es ->
    Left $ \reported ->
      AmbiguousType
        MkAmbiguousType
          { reported,
            name,
            candidates = Alternatives (toGlobal e) (fmap toGlobal es)
          }
  TypeNotLocal e ->
    Left $ \reported ->
      NotLocalType MkNotLocalType {reported, name, reason = ImportedType (toGlobal e)}
  TypeUnsupported declaredAt feature ->
    Left $ \reported ->
      UnsupportedDeclaration
        MkUnsupportedDeclaration {reported, name, declaredAt, feature}

{- Note [Sort variables]

In a clause, the clause's own sort variables are rigid: they compare by
name like any other sort. A term of such a sort can only be passed on.

At a use of a macro with sort variables, the variables are fixed from
the arguments in two passes.

First pass: check the terms that can fix a variable: head variables,
uses and macro names at Macro (...). Each one gives values, or a clash
(a sort that can't match, or a term that can never fit, like 1 at [a]).
Other terms at a variable wait. A variable never stands for Local: a
fresh list clashes. A fresh name at a bare variable waits, and so does
a fresh list that is the list of a spread.

Second pass: the first value of each variable wins. Then:

- a winning Decls value: report its term once, and stop;
- an unfixed variable: check the clashing terms, else take the use as
  it is if some term was taken as it is, else AmbiguousSort;
- else check the waiting terms, every fixing term and the result, with
  the values put in.

The list of a spread in a list at [a] fixes a like any other term: a
variable or a use by its sort. A ':' chain that ends in one is read by
that tail: the tail fixes a, and the heads wait. In the second pass the
list is checked as a spread at the list's sort, so at [Expr] or [Ty] it
can be any list a spread in code takes. The heads are checked against
the tail's elements, and only if the tail fits. A tail that is not a
list fixes nothing, and neither do the heads: only the tail is reported.

Each name is looked up once. Values are put in all at once, since a
value can hold a rigid variable with the same name.
-}

-- | Terms of a use, checked once the sort variables are known.
data Pending m a = Pending
  { -- | The terms that fix variables, in reading order.
    terms :: [Fixing m],
    taken :: Taken,
    -- | The rest of the check, given the values.
    rest :: Map SortVariable Sort -> Reading m a
  }

instance (Functor m) => Functor (Pending m) where
  fmap f p = Pending {terms = p.terms, taken = p.taken, rest = fmap f . p.rest}

instance (Applicative m) => Applicative (Pending m) where
  pure x = Pending {terms = [], taken = NoneTaken, rest = \_ -> pure x}
  p <*> q =
    Pending
      { terms = p.terms ++ q.terms,
        taken = p.taken <> q.taken,
        rest = \vs -> p.rest vs <*> q.rest vs
      }

-- | Whether some term was taken as it is. Such a term fixes nothing.
data Taken = NoneTaken | SomeTaken

instance Semigroup Taken where
  a <> b = case a of
    NoneTaken -> b
    SomeTaken -> SomeTaken

-- | A term that fixes variables.
data Fixing m = Fixing
  { match :: Match,
    -- | Check the term once the values are known.
    check :: Map SortVariable Sort -> Reading m (),
    at :: SrcSpan,
    -- | The term, as written.
    term :: Shown
  }

-- | The first pass, then the second.
type Later m = Compose (Reading m) (Pending m)

-- | Done in the first pass.
now :: (Applicative m) => Reading m a -> Later m a
now x = Compose (pure <$> x)

-- | Like 'andThen', for the pending path: the first part runs in the
-- first pass.
later :: (Monad m) => Reading m a -> (a -> Later m b) -> Later m b
later x k = Compose (x `andThen` (getCompose . k))

-- | The first pass on a term at a parameter. See Note [Sort variables].
pending :: (Monad m) => Env m -> Where -> Sort -> Term -> Later m Term
pending env w s t
  | not (hasVariables s) = now (sorted env w s t)
  | otherwise =
      (\ps r -> r {metadata = r.metadata ++ ps})
        <$> now (traverse (piece env (part w)) t.metadata)
        <*> pendingBare env w s t {metadata = []}

-- | 'pending' on a term with no metadata.
pendingBare :: (Monad m) => Env m -> Where -> Sort -> Term -> Later m Term
pendingBare env w s t = case t.node of
  -- A fresh name fixes nothing: it waits, like a name.
  Bound b | Variable _ <- s, b.sort == freshNameSort -> waiting
  Bound b -> Compose (pure (fixing env t (matchSort s b.sort) again t))
  Use u ->
    Compose $
      ( \used -> case used.sort of
          Just r ->
            fixing
              env
              t
              (matchResult (Returns s) r.result)
              (\vs -> usedAt env (s' vs) t u r)
              used.term
          Nothing -> asItIs used.term
      )
        <$> use env t u (\_ -> pure ())
  Ident i
    | Macro sig <- s ->
        Compose $
          ( \found -> case found of
              Just (e, m) ->
                fixing
                  env
                  t
                  (matchSort s (Macro m))
                  (\vs -> passed env t i (substituteMacro vs sig) m)
                  t {node = Ident i {referent = Just e}}
              Nothing -> asItIs t
          )
            <$> passedName env w sig i
  Spreading _ -> now (inStructure t)
  _
    | Just x <- tupleSpread s t -> now (inStructure x)
    | Just r <- walkParts env parts w s t -> r
    | Variable _ <- s -> waiting
    -- A structure that can never fit: report it, but only once.
    | otherwise -> Compose (pure (fixing env t Clash again t))
  where
    waiting = Compose (pure (waits (\vs -> sorted env w (s' vs) t)))
    parts = Parts {after = later, one = pending, spread = pendingSpread}
    s' vs = substitute vs s
    again vs = () <$ sorted env w (s' vs) t

-- | A term that fixes variables: as written, its match, its check once
-- the values are known, and what the first pass made of it.
fixing ::
  (Applicative m) =>
  Env m ->
  Term ->
  Match ->
  (Map SortVariable Sort -> Reading m ()) ->
  Term ->
  Pending m Term
fixing env t m c x =
  Pending
    { terms = [Fixing {match = m, check = c, at = t.at, term = written}],
      taken = NoneTaken,
      rest = \_ -> pure x
    }
  where
    written = env.shown t.at (pprTerm t)

-- | Terms that fix nothing, checked once the values are known.
waits :: (Map SortVariable Sort -> Reading m a) -> Pending m a
waits k = Pending {terms = [], taken = NoneTaken, rest = k}

-- | A term taken as it is.
asItIs :: (Applicative m) => Term -> Pending m Term
asItIs x = Pending {terms = [], taken = SomeTaken, rest = \_ -> pure x}

-- | The list of a spread at @[a]@ after the first pass.
data PendingList m = PendingList {own :: OwnSort, list :: Pending m Term}

-- | What the list of a spread says about its sort by itself. A chain
-- says what its tail says.
data OwnSort
  = -- | A variable or a use of a list sort, with elements of this sort.
    ListOf Sort
  | -- | A term that can't be a list.
    NotAList
  | -- | A fresh list, a list written out, a comprehension or a use taken
    -- as it is.
    UnknownSort

-- | The first pass on the list of a spread. See Note [Sort variables].
pendingSpread :: (Monad m) => Env m -> WrittenAs -> Sort -> Term -> Later m Term
pendingSpread env written s t = case s of
  Sort.List a@(Variable _) -> Compose ((.list) <$> operand WholeList a t)
  -- No value makes its elements code.
  _ -> pending env w s t
  where
    w = inSpreadList written
    s' vs = substitute vs s
    operand listPart a x =
      (\ps l -> l {list = (\r -> r {metadata = r.metadata ++ ps}) <$> l.list})
        <$> traverse (piece env w) x.metadata
        <*> bareOperand listPart a x {metadata = []}
    bareOperand listPart a x = case x.node of
      -- A fresh list fixes nothing: it waits.
      Bound b
        | WholeList <- listPart,
          b.sort == freshListSort ->
            pure (PendingList UnknownSort (waits (\vs -> spreadIn listPart vs x)))
        | otherwise ->
            pure (PendingList (ownSort b.sort) (fixed listPart (matchSort s b.sort) x))
      Use u ->
        ( \used -> case used.sort of
            Just r ->
              PendingList (resultSort r.result) $
                fixing
                  env
                  x
                  (matchResult (Returns s) r.result)
                  (\vs -> spreadResult env (s' vs) x u r)
                  used.term
            Nothing -> PendingList UnknownSort (asItIs used.term)
        )
          <$> use env x u (\_ -> pure ())
      ConsChain xs tl ->
        operand ChainTail a tl `andThen` \l ->
          (\hs -> l {list = (\ys u -> x {node = ConsChain ys u}) <$> hs <*> l.list})
            <$> heads a xs l.own
      List _ -> generic x
      Unchecked _ -> generic x
      _ -> pure (PendingList NotAList (fixed listPart Clash x))
    generic x = PendingList UnknownSort <$> getCompose (pendingBare env w s x)
    fixed listPart m x = fixing env x m (\vs -> () <$ spreadIn listPart vs x) x
    spreadIn listPart vs = listSpread listPart env written (s' vs)
    -- The heads of a chain, by the sort of its tail. If the tail doesn't
    -- fit, its own check reports it.
    heads a xs tailSort = case tailSort of
      ListOf e ->
        pure . waits $ \vs ->
          if tailFits (s' vs) (Sort.List e)
            then traverse (sorted env w e) xs
            else pure xs
      NotAList -> pure (pure xs)
      UnknownSort -> getCompose (traverse (pending env w a) xs)
    ownSort x = case x of
      Sort.List e -> ListOf e
      _ -> NotAList
    resultSort r = case r of
      Returns x -> ownSort x
      ReturnsDecls -> NotAList

-- | The result of a use at a sort, as 'bare' and 'hole' check it.
usedAt :: (Applicative m) => Env m -> Sort -> Term -> Use -> MacroSort -> Reading m ()
usedAt env s t u r = case s of
  Leaf ExprSort -> holeResult env ExprHole t u r
  Leaf TySort -> holeResult env TypeHole t u r
  _ -> useResult env s t u r

-- | The winning value of a variable, and the term that gave it, by
-- its place in reading order.
data Win = Win {by :: Int, value :: Result}
  deriving (Eq)

-- | The second pass of a use. See Note [Sort variables].
decide ::
  (Monad m) =>
  Term ->
  Use ->
  MacroSort ->
  (MacroSort -> Reading m ()) ->
  Pending m [Term] ->
  Reading m Used
decide t u m result p
  | d : ds <- declsTerms = failWith (d :| ds)
  | v : vs <- unfixed = case clashes of
      [] -> unsettled (v :| vs)
      _ -> checks clashes `andThen` \() -> unsettled (v :| vs)
  | otherwise =
      (\as () () -> Used {term = t {node = Use u {arguments = as}}, sort = Just m'})
        <$> p.rest values
        <*> checks p.terms
        <*> result m'
  where
    checks = traverse_ (\f -> f.check values)
    numbered = zip [0 :: Int ..] p.terms
    -- The first value of each variable, and the term that gave it.
    winners =
      Map.fromListWith
        (\_ first -> first)
        [(x.variable, Win {by = i, value = x.value}) | (i, f) <- numbered, x <- fixes f]
    fixes f = case f.match of
      Matched xs -> xs
      Clash -> []
    values = Map.mapMaybe (\v -> sortOf v.value) winners
    sortOf r = case r of
      Returns s -> Just s
      ReturnsDecls -> Nothing
    m' = substituteMacro values m
    unfixed = filter (`Map.notMember` winners) (macroVariables m)
    clashes = [f | f <- p.terms, f.match == Clash]
    -- One message per term, for its first variable that is Decls.
    declsTerms =
      [ declsVariable f v
      | (i, f) <- numbered,
        Just v <- [listToMaybe [x.variable | x <- fixes f, declsBy i x]]
      ]
    -- The winning value of the variable is Decls, from this term.
    declsBy i x = Map.lookup x.variable winners == Just Win {by = i, value = ReturnsDecls}
    declsVariable f v =
      SortMismatch
        MkSortMismatch
          { problem =
              DeclsVariable
                MkDeclsVariable
                  { at = f.at,
                    term = f.term,
                    macro = u.macro.name,
                    variable = varName v
                  }
          }
    unsettled vs
      | SomeTaken <- p.taken = pure Used {term = t, sort = Nothing}
      | otherwise = failWith (fmap ambiguous vs)
    ambiguous v =
      AmbiguousSort
        MkAmbiguousSort {at = t.at, macro = u.macro.name, variable = varName v}
    varName (SortVariable (LexicalFastString v)) = mkRdrUnqual (mkTyVarOccFS v)
    failWith ds = Compose (pure (Unreadable ds))

-- | Which code: expression or type.
data CodeSort = ExprCode | TyCode

-- | The sort of a piece of code.
codeSort :: CodeSort -> Sort
codeSort c = case c of
  ExprCode -> Leaf ExprSort
  TyCode -> Leaf TySort

-- | The hole that stands for a piece of code.
codeHole :: CodeSort -> HoleKind
codeHole c = case c of
  ExprCode -> ExprHole
  TyCode -> TypeHole

-- | The lists a spread takes where its elements are code: those whose
-- elements a hole there takes. A chain can't end in a fresh list.
codeLists :: ListPart -> CodeSort -> [Sort]
codeLists listPart c = case listPart of
  WholeList -> map Sort.List (holeSorts (codeHole c))
  ChainTail -> resultLists c

-- | The lists a spread takes there from a use.
resultLists :: CodeSort -> [Sort]
resultLists = map Sort.List . resultSorts . codeHole

-- | The code a list holds, if its elements are code.
listCode :: Sort -> Maybe CodeSort
listCode s = case s of
  Sort.List (Leaf ExprSort) -> Just ExprCode
  Sort.List (Leaf TySort) -> Just TyCode
  _ -> Nothing

-- | Whether a chain that ends in a list of the second sort can be spread
-- in a list read against the first: any such chain a spread in code takes
-- where the elements are code, else exactly that sort.
tailFits :: Sort -> Sort -> Bool
tailFits s l = case listCode s of
  Just c -> l `elem` codeLists ChainTail c
  Nothing -> l == s

-- | The list of a spread in a list read against a list sort, or the tail
-- of its chain.
listSpread ::
  (Monad m) => ListPart -> Env m -> WrittenAs -> Sort -> Term -> Reading m Term
listSpread listPart env written s t = case listCode s of
  Just c -> (.term) <$> codeListAt listPart env written c t
  Nothing -> sorted env (inSpreadList written) s t

-- | The result of a use that is the list of a spread, at a list sort.
spreadResult ::
  (Applicative m) => Env m -> Sort -> Term -> Use -> MacroSort -> Reading m ()
spreadResult env s = case listCode s of
  Just c -> codeListResult env c
  Nothing -> useResult env s

-- | The result of a use that is the list of a spread whose elements are
-- code.
codeListResult ::
  (Applicative m) => Env m -> CodeSort -> Term -> Use -> MacroSort -> Reading m ()
codeListResult env c t u m = case m.result of
  Returns s | s `elem` resultLists c -> pure ()
  r -> mismatch env (InResult u.macro.name) (sortsOr (resultLists c)) (useTerm r) t

-- | The checked list of a spread whose elements are code, and the sort of
-- its elements.
data CodeList = CodeList {term :: Term, element :: Sort}

-- | The list of a spread whose elements are code. See Note [Checking sorts].
codeList :: (Monad m) => Env m -> WrittenAs -> CodeSort -> Term -> Reading m CodeList
codeList = codeListAt WholeList

-- | 'codeList' for the list or for the tail of its chain.
codeListAt ::
  (Monad m) => ListPart -> Env m -> WrittenAs -> CodeSort -> Term -> Reading m CodeList
codeListAt listPart env written c t =
  (\ps l -> CodeList l.term {metadata = l.term.metadata ++ ps} l.element)
    <$> traverse (piece env w) t.metadata
    <*> bareList t {metadata = []}
  where
    w = inSpreadList written
    bareList x = case x.node of
      Ident i | localBinder env i -> wrong LocalBinderTerm x
      Bound b
        | Sort.List e <- b.sort,
          b.sort `elem` codeLists listPart c ->
            pure (CodeList x e)
        -- A fresh list at the end of a chain.
        | b.sort `elem` codeLists WholeList c ->
            wrongAt InSpreadTail (boundTerm env (unLoc b.name) b.sort) x
        | otherwise -> wrong (boundTerm env (unLoc b.name) b.sort) x
      Use u -> used <$> use env x u (codeListResult env c x u)
      ConsChain xs tl ->
        codeListAt ChainTail env written c tl `andThen` \l ->
          (\ys -> CodeList x {node = ConsChain ys l.term} l.element)
            <$> traverse (sorted env w l.element) xs
      List _ -> writtenOut x
      Unchecked _ -> writtenOut x
      _ -> wrong (byWriting written) x
    writtenOut x = (`CodeList` codeSort c) <$> bare env w (Sort.List (codeSort c)) x
    wrong = wrongAt w.place
    wrongAt place = mismatch env place (sortsOr (codeLists listPart c))
    used u = CodeList u.term $ case u.sort of
      Just MacroSort {result = Returns (Sort.List e)} -> e
      -- Taken as it is.
      _ -> codeSort c

-- | A term with no metadata at @Expr@ or @Ty@. See Note [Checking sorts].
codeAt :: (Monad m) => Env m -> Where -> CodeSort -> Term -> Reading m Term
codeAt env w c t = case (c, w.writtenAs) of
  (ExprCode, AsExpression) -> case t.node of
    Code k | ExprSyntax _ <- k.syntax -> holes env w k t
    Code k | TySyntax _ <- k.syntax -> wrong TypeTerm
    TypeForm x ->
      (\x' -> t {node = TypeForm x'}) <$> sorted env w' {writtenAs = AsType} ty x
    -- A list expression.
    Unchecked l -> loopTerm env andThen t l (\env' -> sorted env' w' (codeSort c))
    _ -> neutral ExprHole ExpressionTerm
  (ExprCode, AsType) -> case t.node of
    Ident _ -> pure t
    Lit _ -> pure t
    Bound _ -> hole env w ExprHole t
    Use _ -> hole env w ExprHole t
    _ -> wrong TypeTerm
  (TyCode, AsType) -> case t.node of
    Code k | TySyntax _ <- k.syntax -> holes env w k t
    _ -> neutral TypeHole TypeTerm
  (TyCode, AsExpression) -> case t.node of
    Ident _ -> pure t
    Bound _ -> hole env w TypeHole t
    Use _ -> hole env w TypeHole t
    -- The keyword is dropped: the term is a type.
    TypeForm x -> sorted env w' {writtenAs = AsType} ty x
    _ -> wrong ExpressionTerm
  where
    w' = part w
    ty = Leaf TySort
    again = sorted env w' (codeSort c)
    -- A part, or a spread of a list of them.
    element x = case x.node of
      Spreading y ->
        (\l -> x {node = Spreading l.term}) <$> codeList env w.writtenAs c y
      _ -> again x
    wrong k = mismatch env w.place (sortShown (codeSort c)) k t
    -- The forms that are code as they are, their parts code too.
    neutral h k = case t.node of
      Ident _ -> pure t
      Lit _ -> pure t
      Unit -> pure t
      List xs -> (\ys -> t {node = List ys}) <$> traverse element xs
      Tuple a b cs ->
        (\a' b' cs' -> t {node = Tuple a' b' cs'})
          <$> element a
          <*> element b
          <*> traverse element cs
      App f xs -> (\f' ys -> t {node = App f' ys}) <$> again f <*> traverse element xs
      ConsChain xs tl ->
        (\ys u -> t {node = ConsChain ys u}) <$> traverse again xs <*> hole env w' h tl
      Annotated e k' ->
        (\e' k'' -> t {node = Annotated e' k''})
          <$> again e
          <*> sorted env w' {writtenAs = AsType} ty k'
      Bound _ -> hole env w h t
      Use _ -> hole env w h t
      _ -> wrong k

-- | The holes of code, by site.
holes :: (Monad m) => Env m -> Where -> Code -> Term -> Reading m Term
holes env w c t = (\hs -> t {node = Code (withHoles hs c)}) <$> traverse one c.holes
  where
    one h = Hole h.site <$> at h.site h.term
    at k x = case k of
      ExprSite -> hole env w ExprHole x
      TypeSite -> hole env w TypeHole x
      NameSite -> hole env w (byCase x) x
      OperatorSite -> hole env w (byCase x) x
      PatternSite -> hole env w PatternHole x
      LineSite -> hole env w LineHole x
      SpreadSite e -> case e of
        ExprElements -> (.term) <$> codeList env AsExpression ExprCode x
        TypeElements -> (.term) <$> codeList env AsType TyCode x
        FieldElements -> exactly (Sort.Annotated (Leaf VarSort) (Leaf TySort)) x
        ConstructorElements -> exactly (Shape constrEntity) x
        PatternElements -> freshList x
      LoopSite _ -> case x.node of
        Unchecked l -> loopTerm env andThen x l (\env' r -> code env' r)
        _ -> pprPanic "Macrame.Internal.Check.holes" (pprTerm x)
    code env' r = case r.node of
      Code k -> holes env' w k r
      _ -> pprPanic "Macrame.Internal.Check.holes" (pprTerm r)
    exactly s = sorted env (inSpreadList AsType) (Sort.List s)
    -- The operand of a Spread in a pattern: a fresh list.
    freshList x = case x.node of
      Bound b
        | b.sort == freshListSort -> pure x
        | otherwise -> notFresh (boundTerm env (unLoc b.name) b.sort) x
      Ident i
        | localBinder env i -> notFresh LocalBinderTerm x
        | UpperName <- nameForm i.name -> notFresh UppercaseName x
      _ -> notFresh UnboundName x
    notFresh = mismatch env InSpreadList (sortShown freshListSort)
    byCase x = case x.node of
      Bound b | UpperName <- nameForm (unLoc b.name) -> ConHole
      _ -> VarHole

-- | A term at a hole. See Note [Checking sorts].
hole :: (Monad m) => Env m -> Where -> HoleKind -> Term -> Reading m Term
hole env w k t =
  (\ps r -> r {metadata = r.metadata ++ ps})
    <$> traverse (piece env (part w)) t.metadata
    <*> inner t {metadata = []}
  where
    inner x = case x.node of
      Bound b
        | b.sort `elem` holeSorts k -> pure x
        | otherwise ->
            -- Shown by its name: the source of an operator site has
            -- backticks.
            mismatchAt
              (ForName (unLoc b.name))
              (holeExpected k)
              (boundTerm env (unLoc b.name) b.sort)
              (getLocA b.name)
              (Shown (ppr (unLoc b.name)))
      Use u -> (.term) <$> use env x u (holeResult env k x u)
      _ -> case k of
        TypeHole -> codeAt env w {writtenAs = AsType} TyCode x
        _ -> codeAt env w {writtenAs = AsExpression} ExprCode x

-- * Loops

-- | A loop whose qualifiers are checked: the scope they make, and the
-- repeated code, read but not checked.
data Opened m = Opened {env :: Env m, qualifiers :: [Qualifier], repeated :: Term}

-- | A loop: its qualifiers, then its repeated code with the check
-- given, in the loop's scope. A loop over a use taken as it is stays
-- unchecked. See Note [Checking sorts].
loopTerm ::
  (Monad m, Applicative f) =>
  Env m ->
  (Reading m (Maybe (Opened m)) -> (Maybe (Opened m) -> f Term) -> f Term) ->
  Term ->
  LoopSyntax ->
  (Env m -> Term -> f Term) ->
  f Term
loopTerm env after t l check =
  after (openLoop env l) $ \o -> case o of
    Nothing -> pure t
    Just x ->
      (\r -> t {node = Loop MkLoop {at = l.at, qualifiers = x.qualifiers, repeated = r}})
        <$> check x.env x.repeated

-- | Check the qualifiers of a loop, and read its repeated code. Nothing
-- if a generator's list is a use taken as it is.
openLoop :: (Monad m) => Env m -> LoopSyntax -> Reading m (Maybe (Opened m))
openLoop env0 l = go env0 [] l.qualifiers
  where
    go env done qs = case qs of
      [] ->
        Compose (Readable <$> traverse_ env.unused (unusedInLoop l (reverse done)))
          *> (opened env (map (.qualifier) (reverse done)) <$> fromGot (readRepeated' env))
      q : rest ->
        qualifier env (usedAfter rest) q `andThen` \r -> case r of
          Nothing -> pure Nothing
          Just (env', q') -> go env' (CheckedQualifier {syntax = q, qualifier = q'} : done) rest
    opened env qs r = Just Opened {env, qualifiers = qs, repeated = r}
    readRepeated' env = readRepeated env.lookups.tag env.here (inScope env) l.repeated
    -- What the code after a qualifier spells, the lets of loops left out.
    usedAfter rest =
      Set.unions (map spellingsOutsideLoopLets (generatorLists rest))
        <> repeatedSpellings spellingsOutsideLoopLets l.repeated

-- | One qualifier, with what the code after it spells: the scope it
-- makes, and the qualifier checked. Nothing for a generator over a use
-- taken as it is.
qualifier ::
  (Monad m) =>
  Env m ->
  Set LexicalFastString ->
  ExprLStmt GhcPs ->
  Reading m (Maybe (Env m, Qualifier))
qualifier env used (L _ s) = case s of
  BindStmt _ pat xs ->
    fromGot (readBodyExpr env.lookups.tag env.here (inScope env) xs) `andThen` \t ->
      generatorList env t `andThen` \g -> case g of
        Nothing -> pure Nothing
        Just (srt, list) ->
          Compose (readPattern patternEnv srt pat) `andThen` \p ->
            Compose (Readable <$> env.fallible p) `andThen` \bad ->
              if bad
                then reject (fallible pat)
                else case loopClashes env.scope p of
                  d : ds -> Compose (pure (Unreadable (d :| ds)))
                  [] ->
                    let env' = scoped (withLoopVariables p env.scope) env
                     in pure (Just (env', Generator p list))
  LetStmt _ binds -> case readLetBindings env.scope used binds of
    Left ds -> Compose (pure (Unreadable ds))
    Right cn -> pure (Just (scoped cn.scope env, LetBindings cn.bindings))
  -- The reader lets only generators and lets through.
  _ -> pprPanic "Macrame.Internal.Check.qualifier" (ppr s)
  where
    patternEnv =
      Pattern.Env
        { lookups = env.lookups,
          here = env.here,
          shown = \q -> env.shown (getLocA q) (ppr q)
        }
    fallible pat =
      MalformedEach
        MkMalformedEach
          { at = getLocA pat,
            problem = FallibleGenerator (env.shown (getLocA pat) (ppr pat))
          }

-- | The list of a generator, checked, and the sort of its elements.
-- Nothing for a use taken as it is. See Note [Checking sorts].
generatorList :: (Monad m) => Env m -> Term -> Reading m (Maybe (Sort, Term))
generatorList = generatorListAt WholeList

-- | What part of the list of a generator or a spread a term is.
data ListPart = WholeList | ChainTail

-- | 'generatorList' for the list or for the tail of its chain.
generatorListAt ::
  (Monad m) => ListPart -> Env m -> Term -> Reading m (Maybe (Sort, Term))
generatorListAt listPart env t =
  (\ps g -> (\(srt, x) -> (srt, x {metadata = x.metadata ++ ps})) <$> g)
    <$> traverse (piece env w) t.metadata
    <*> bareList t {metadata = []}
  where
    w = Where {place = InGeneratorList, writtenAs = AsExpression, argument = Nothing}
    bareList x = case x.node of
      Bound b
        -- A chain can't end in a fresh list.
        | ChainTail <- listPart,
          b.sort == freshListSort ->
            mismatch
              env
              InGeneratorTail
              listNotFresh
              (boundTerm env (unLoc b.name) b.sort)
              x
        | Sort.List srt <- b.sort -> pure (Just (srt, x))
        | otherwise ->
            mismatch env w.place anyList (boundTerm env (unLoc b.name) b.sort) x
      Use u -> listOf <$> use env x u (listResult x)
      ConsChain xs tl ->
        generatorListAt ChainTail env tl `andThen` \g -> case g of
          Nothing -> pure Nothing
          Just (srt, tl') ->
            (\ys -> Just (srt, x {node = ConsChain ys tl'}))
              <$> traverse (sorted env (part w) srt) xs
      List _ -> exprs x
      Unchecked _ -> exprs x
      _ -> mismatch env w.place anyList ExpressionTerm x
    exprs x = (\y -> Just (Leaf ExprSort, y)) <$> sorted env w (Sort.List code) x
    code = Leaf ExprSort
    listResult x m = case m.result of
      Returns (Sort.List _) -> pure ()
      r -> mismatch env w.place anyList (useTerm r) x
    listOf used = case used.sort of
      Just MacroSort {result = Returns (Sort.List srt)} -> Just (srt, used.term)
      _ -> Nothing

-- | The loop variables of a pattern spelled like something in scope.
loopClashes :: Scope -> Pattern -> [Diagnostic]
loopClashes scope p =
  [ MalformedNameBinding
      MkMalformedNameBinding
        { problem =
            BoundTwice
              MkBoundTwice
                { name = unLoc v.name,
                  first,
                  second = getLocA v.name,
                  binders = MkBinders {first = k, second = LoopVariable}
                }
        }
  | v <- firstPlaces (variablesOf p),
    Just InScope {at = first, kind = k} <- [clash v]
  ]
  where
    clash v = case Map.lookup (spelling v) scope.variables of
      Just x -> Just InScope {at = getLocA x.variable.name, kind = x.kind}
      Nothing ->
        (\x -> InScope {at = getLocA x.name, kind = Placeholder})
          <$> Map.lookup (spelling v) scope.placeholders

-- | Where something in scope is bound, and what it is.
data InScope = InScope {at :: SrcSpan, kind :: ParameterKind}

-- | The scope with the loop variables of a pattern.
withLoopVariables :: Pattern -> Scope -> Scope
withLoopVariables p scope =
  scope
    { variables =
        Map.union
          ( Map.fromList
              [ (spelling v, MkScopeVariable {kind = LoopVariable, variable = v})
              | v <- firstPlaces (variablesOf p)
              ]
          )
          scope.variables
    }

-- | Each variable at its first place.
firstPlaces :: [Term.Variable] -> [Term.Variable]
firstPlaces = go Set.empty
  where
    go seen vs = case vs of
      [] -> []
      v : rest
        | Set.member (spelling v) seen -> go seen rest
        | otherwise -> v : go (Set.insert (spelling v) seen) rest

-- | The loop variables and placeholders of a loop that nothing after
-- them spells: no later generator list, no binding of the loop's lets,
-- not the repeated code. Names that start with @_@ are left out.
unusedInLoop :: LoopSyntax -> [CheckedQualifier] -> [UnusedMacroParameter]
unusedInLoop l qs =
  concat (zipWith one (drop 1 (tailsOf (map (.syntax) qs))) (map (.qualifier) qs))
  where
    tailsOf xs = case xs of
      [] -> [[]]
      _ : rest -> xs : tailsOf rest
    lets =
      Set.fromList
        [ s
        | CheckedQualifier {qualifier = LetBindings ns} <- qs,
          b <- nameBindings ns,
          s <- namesUsed b.value
        ]
    repeated = repeatedSpellings spellingsInside l.repeated
    one rest q = [u | u <- introduced q, idle rest u]
    introduced q = case q of
      Generator p _ ->
        [unused ((.name) v) LoopVariable | v <- firstPlaces (variablesOf p)]
      LetBindings ns ->
        [ unused b.placeholder Placeholder
        | b <- sortBy (\x y -> leftmost_smallest x.at y.at) (nameBindings ns)
        ]
    idle rest u =
      not (Set.member s (listsIn rest <> lets <> repeated))
        && take 1 (occNameString (rdrNameOcc u.name)) /= "_"
      where
        s = LexicalFastString (occNameFS (rdrNameOcc u.name))
    listsIn rest = Set.unions (map spellingsInside (generatorLists rest))
    unused n k = MkUnusedMacroParameter {at = getLocA n, name = unLoc n, kind = k}

-- | A qualifier as written, and checked.
data CheckedQualifier = CheckedQualifier
  { syntax :: ExprLStmt GhcPs,
    qualifier :: Qualifier
  }

-- | The lists of the generators among some qualifiers.
generatorLists :: [ExprLStmt GhcPs] -> [LHsExpr GhcPs]
generatorLists qs = [xs | L _ (BindStmt _ _ xs) <- qs]

-- | What some repeated code spells, by a function on syntax.
repeatedSpellings ::
  (forall a. (Data a) => a -> Set LexicalFastString) ->
  RepeatedSyntax ->
  Set LexicalFastString
repeatedSpellings f r = case r of
  ElementSyntax e -> f e
  EquationSyntax b -> f b
  AlternativeSyntax m -> f m
  SignatureSyntax sig -> f sig

-- | The same environment, with another scope. Built in full: @scope@ is
-- also a field of t'ClauseNames', so a record update would be ambiguous.
scoped :: Scope -> Env m -> Env m
scoped s env =
  Env
    { lookups = env.lookups,
      macro = env.macro,
      typeName = env.typeName,
      scope = s,
      here = env.here,
      fallible = env.fallible,
      unused = env.unused,
      localNames = env.localNames,
      shown = env.shown
    }

-- | The sorts of what is in scope, for the readers.
inScope :: Env m -> Variables
inScope env = scopeVariables env.scope

-- | A result of the readers, as a verdict.
fromGot :: (Functor m) => m (Got a) -> Reading m a
fromGot =
  Compose
    . fmap
      ( \g -> case g of
          Got a -> Readable a
          Rejected ds -> Unreadable ds
      )
