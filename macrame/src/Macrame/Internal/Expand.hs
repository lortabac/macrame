{-# LANGUAGE MonoLocalBinds #-}

-- | Expanding the uses of macros. Pure.
--
-- See Note [Expansion].
module Macrame.Internal.Expand
  ( -- * Tables
    Clause (..),
    Clauses (..),
    Table,
    ExpandEnv (..),
    Selectors (..),
    selectorsOf,
    Limits (..),
    limitsOf,
    bindingSpans,

    -- * Expanding
    Rewritten (..),
    expandModule,
    generatedType,

    -- * Internal

    -- | Exported for the unit tests.
    Outcome (..),
    Expanded (..),
    expandUse,
    normalise,
  )
where

import Control.Monad (ap, liftM, when)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Data (Data, gmapT)
import Data.Foldable (toList, traverse_)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Data.Strict qualified as Strict
import GHC.Driver.DynFlags (DynFlags, xopt)
import GHC.Hs
  ( GhcPs,
    HsExpr (..),
    HsType (..),
    LHsDecl,
    LHsExpr,
    LHsType,
    noExtField,
  )
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Annotation (LocatedN, getLocA, noAnn, noAnnSrcSpan)
import GHC.Types.Basic (PromotionFlag (..))
import GHC.Types.Name.Occurrence
  ( OccName,
    fieldOcc_maybe,
    isTcClsNameSpace,
    isTcOcc,
    isTvNameSpace,
    occNameFS,
    occNameSpace,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    getBufSpan,
    isSubspanOf,
    removeBufSpan,
    unLoc,
  )
import GHC.Unit.Module (Module, ModuleName, moduleName)
import GHC.Utils.Outputable (SDoc, ppr, text, (<+>))
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Capture (Recorded (..))
import Macrame.Internal.Check (TypeResolution (..), typeVerdict)
import Macrame.Internal.Clause (snippet)
import Macrame.Internal.Description
  ( Constructors (..),
    Description (..),
    dataDescTerm,
    isRecCon,
  )
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    AmbiguousName (..),
    ArgumentNotAName (..),
    ClauseLine (..),
    Diagnostic (..),
    Expansion (..),
    Frame (..),
    GeneratedNameMismatch (..),
    GeneratingLine (..),
    Global,
    MacroCycle (..),
    MacroExpansionTooDeep (..),
    MacroExpansionTooLarge (..),
    NoMatchingMacroClause (..),
    NotLocalReason (..),
    NotLocalType (..),
    Reported (..),
    SizeLimit (..),
    UnknownType (..),
    UnknownTypeReason (..),
  )
import Macrame.Internal.Hygiene
  ( FreshCount (..),
    Renaming (..),
    TypeArguments,
    renameLocals,
  )
import Macrame.Internal.Match (Bindings, match, matchHead)
import Macrame.Internal.Names (Built (..), NameBindings, NameFailure (..), buildNames)
import Macrame.Internal.Options (Options (..))
import Macrame.Internal.Pattern (Pattern)
import Macrame.Internal.References
  ( AmbiguousHit (..),
    BodyNames (..),
    Choice (..),
    DefinedName (..),
    Landed (..),
    LandedAs (..),
    NameClass (..),
    OwnLanding (..),
    ReferenceKind (..),
    ResolveEnv (..),
    ResolvedBody (..),
    ResolvedName (..),
    Resolving (..),
    capturable,
    definedBy,
    exclusionsOf,
    landingChoice,
    marker,
    markersIn,
    methodBinderSpans,
    placeholderSpaces,
    referenceOf,
    resolveBody,
    resolvedIn,
  )
import Macrame.Internal.Regroup (Origin (..), Sourced (..), regroupDecls)
import Macrame.Internal.Resolve (Resolved)
import Macrame.Internal.Scope (Entity (..), definedNames, toGlobal)
import Macrame.Internal.Sort (Result (..))
import Macrame.Internal.Stub (descOfEntity, standInType, standInValue)
import Macrame.Internal.Term
  ( Bound (..),
    Code,
    Elements (..),
    Hole (..),
    Identifier (..),
    Landing (..),
    Loop (..),
    Meaning (..),
    NameAnswers (..),
    Node (..),
    Piece (..),
    Qualifier (..),
    SiteKind (..),
    Sorted (..),
    SourcePlace,
    Term (..),
    Use (..),
    Written (at),
    WrittenAs (..),
    erase,
    identical,
    identifierWith,
    noSyntaxInside,
    pprPattern,
    pprTerm,
    relocateCode,
    size,
    sourcePlace,
    traverseParts,
    useWithArguments,
    useWithMacro,
    withHoles,
    withMeaning,
  )
import Macrame.Internal.Walk
  ( Event (..),
    ExprUse (..),
    NameRole (..),
    TypeUse (..),
    What (..),
    declQuotations,
    exprUse,
    lineUse,
    typeUse,
  )
import Macrame.Internal.Writer (asOneExpr, asOneType, writeDecls)

{- Note [Expansion]

Each outermost use is expanded on its own, as a root:

1. Its arguments are expanded first, each once, before matching. A use
   met in an argument is a root of its own: it was written in the
   module, not by the macro whose argument it is.
2. The first clause whose head matches the arguments is picked. None:
   NoMatchingMacroClause, even if coverage said complete: that would
   be a bug of the coverage check.
3. The local binders of the body get fresh names, numbered on within
   the outermost use: see Note [Hygiene] in "Macrame.Internal.Hygiene".
   Then the name bindings of the clause are built, fresh lists with the
   next numbers: see Note [Name bindings] in "Macrame.Internal.Names".
   Then the body is instantiated: each head variable becomes the term it
   is bound to, as it is, and each placeholder what was built for it;
   each use in the body is expanded there, with the same rules; the rest
   of the body is copied.
4. The use's own metadata goes after the result's: metadata passes
   from one macro to the next. It is erased only when the whole
   outermost use is done.

Locations: the code a body gives carries the location of the root use,
and so does a built name. The terms a head variable is bound to keep
their own. So an error GHC finds in generated code points at the use,
and one in an argument points into the argument. A use nested in an
argument is its own root, so its code carries its own location.
Relocation is done while instantiating: afterwards the two can't be
told apart. The offsets in a location tell the names of this module's
clauses apart: see Note [Captured names] in "Macrame.Internal.Capture".

A name at a binder in code (a pattern variable, a function name, a
type variable binder) can't take a qualified name: ArgumentNotAName.
Other names in code (a constructor in a pattern, a field label, an
operator in backticks, a name quote) can. The constructors and record
fields a spread declares bind too: there the error quotes the operand
of the spread.

Spreads: the operand of a spread is instantiated, and must then be a
list: the checker saw to that. Its elements take its place, and its
metadata is dropped. A tuple left with one part is that part, with the
tuple's metadata after its own; with none it is (). An application
left with no argument is its function, with the metadata after its
own. A spread site in code gets the list as its term: the writer puts
the elements in. In a pattern the elements are fresh names, and they
bind.

Loops: a loop becomes the list of its copies. Its qualifiers run left
to right, with the bindings so far: a generator's list is
instantiated, its metadata dropped, and the rest runs once per element,
with the pattern's variables bound to it; a let adds its placeholders,
built as the where part's are. When no qualifier is left, the repeated
term is instantiated: that is one copy. A loop in code is a hole whose
term becomes the copies: the writer puts them in place of the
placeholder. The checker made sure that every pattern matches.

Names of bodies: a body of another module is renamed first, then its
names are looked up in what its table stored: see
Note [Names resolved where they are written] in
"Macrame.Internal.References". An identifier is decided where it
lands: the root's result lands where the use is written (an
expression or a type; a line has no single place), a term bound to a
head variable lands where the variable is, a hole of code by its
site. An argument of a use lands only once it is bound.

A use whose result is declarations is expanded twice. The first run
resolves nothing; the names its declarations define at top level are
collected from its result. The second run resolves, and leaves those
names as written. Expansion is pure, so both runs agree on the names.
The second run's result is kept. If the first run fails, its outcome
is kept: the error is reported once.

An ambiguous name becomes a marker. A marker left in the final result
is reported as AmbiguousName, with the use chain and the name's source
line.

A name of this module's clauses that lands as a value is recorded, to
check it for capture after renaming: see Note [Captured names] in
"Macrame.Internal.Capture".

GeneratedNameMismatch is judged when every use is done. A use's
references are the names it resolved to an entity that are still in
its result. A reference clashes when another line defines a name with
its spelling and kind, where the reference can see it: a line of the
module defines names for every use, a line of a [d| |] quotation only
for the uses inside that quotation. The message says when the line is
in a quotation. Without field selectors, a generated field is not a
value, so it doesn't clash with a name. A label of an update clashes
only with generated fields, with or without selectors. Hand-written
definitions never count. Not judged: names written qualified, binders,
method binders of an instance, field labels written in code in a
construction or pattern. A label that a
variable supplies is still judged as a name. The warning is at the
use, with the first use that defines the name. The types the lines
of the module define also refine UnknownType and ResolutionMismatch:
see 'generatedType'.

Some uses can't be expanded: one of a macro that is not in the table
(suspended, or with errors of its own). Meeting one anywhere abandons
the whole outermost use, with no message: it gets a stand-in (see
Note [Stand-ins]).

A use of a declaration macro is a line. Its declarations go in place
of the line, in order: a line in a body is a hole, and the writer puts
the declarations of its term there; a line in the module is replaced
by the rewrite. Then the equations of each list are joined again: see
Note [Regrouping equations] in "Macrame.Internal.Regroup".

A use in a type is replaced by one type, parenthesised unless an atom.
The type variables of a type body that are not head variables are
copied as written, with no renaming: in a signature they become the
signature's own variables.

The chain: the uses being expanded, innermost first. A root starts a
new one. A use in a body adds a frame on top of the use whose body it
is in. A use in an argument of a use in a body is expanded before that
use, on the same chain. Each use gets its frame before it is checked,
so the use that fails is always the innermost frame.

Each use, once its arguments are done, is checked in this order. The
limits are in 'Limits', set by the options max-depth, max-expansions
and max-nodes:

1. Cycle: a use on the chain with the same macro and identical
   arguments (positions don't count) would loop: MacroCycle. Fresh
   names differ at each expansion, so an argument that holds a local
   binder of a body never repeats: the depth limit stops it. The size
   of each argument is compared first, so arguments that change, like
   a growing list or an accumulator, stay cheap. Uses side by side, or
   in two arguments, are not on each other's chain.
2. Depth: the root is depth 1. More than max-depth frames:
   MacroExpansionTooDeep.
3. Count: each use that gets here counts one expansion, one that then
   fails to match included. The count is for the outermost use, the
   roots in its arguments included. More than max-expansions:
   MacroExpansionTooLarge.
4. Nodes: an argument, and then the result, bigger than max-nodes
   (see 'size'): MacroExpansionTooLarge. Terms half built are not
   measured.

Both size errors name the macro of the outermost use, since the limits
are for it, but are reported at the use that fails, with its chain.

The first error stops the whole outermost use, so it is reported once.

descOf has no clauses. Its body is the description of the declaration
it names (see Note [Describing a type] in "Macrame.Internal.Describe"),
instantiated at the type name, under its own frame. It is checked and
counted like any use.

- A name written in another module is NotLocalType. It is never
  looked up.
- Any other name with no type referent (a variable's term, a built
  name, a use's result) is resolved under descOf's frame, before the
  checks, in the segment where it is. A built name, or a clause name
  passed on, is at the outermost use.
- Errors carry the chain and quote the descOf use. The answer is kept,
  to compare with GHC.

Uses in field types of described declarations are expanded first, as
roots. Then the other uses. Each descOf expands its declaration's
field uses again, nested on its chain.

- A field use that failed as a root has its error already, at the
  declaration. A descOf that reads that declaration is abandoned with
  no message.
- A field use that only fails inside a descOf (a limit of that
  outermost use, say) is that use's error.
- Errors in field uses quote nothing: the declaration is in the
  module.
- A declaration whose field types don't read is reported once.

Quoted line: an error at a use written in a clause quotes that use,
from the clause's text, with its position. For ArgumentNotAName it is
the head variable, at the binder or in the name expression. Another
error of a name binding quotes the part that fails: the dropPrefix for
NamePrefixMismatch, the whole binding for MalformedMacroName. An error
at the outermost use, or at a root in its arguments, quotes nothing:
the use is in the module.
-}

-- * Tables

-- | One clause of a macro.
data Clause = Clause
  { patterns :: [Pattern],
    -- | The @where@ part.
    names :: NameBindings,
    body :: Term,
    -- | The text the body's buffer offsets point into, for quoted
    -- lines: the module's source, or the clause's stored text.
    source :: Maybe String,
    -- | What the names of the body were where it was written. See
    -- Note [Names resolved where they are written] in
    -- "Macrame.Internal.References".
    references :: BodyNames
  }

-- | The clauses of a macro, in order.
data Clauses = Clauses {macro :: Global, clauses :: NonEmpty Clause}

-- | The macros that can be expanded, by what their names refer to.
type Table = Map Entity Clauses

-- | What expansion needs from the module.
data ExpandEnv = ExpandEnv
  { table :: Table,
    -- | The module being compiled: built names are written there.
    here :: Module,
    -- | Where names bind, in the clause bodies: binders and top-level
    -- definitions, from the walk.
    binders :: Set SourcePlace,
    limits :: Limits,
    -- | The local declarations descOf can read, by name.
    descriptions :: Map OccName Description,
    -- | Resolve the type named after descOf when the name arrives during
    -- expansion, in the segment where it is.
    typeName :: LocatedN RdrName -> TypeResolution,
    -- | Whether the module turns RequiredTypeArguments on: bodies are
    -- renamed for the module where they are compiled.
    typeArguments :: TypeArguments,
    -- | Whether the module's fields have selectors.
    selectors :: Selectors
  }

-- | Whether record fields have selectors: with NoFieldSelectors, a
-- field is not a value.
data Selectors = WithSelectors | WithoutSelectors

-- | Whether a module's fields have selectors.
selectorsOf :: DynFlags -> Selectors
selectorsOf d
  | xopt LangExt.FieldSelectors d = WithSelectors
  | otherwise = WithoutSelectors

-- | The limits on expansion. See Note [Expansion].
data Limits = Limits
  { -- | How many uses can nest.
    depth :: Int,
    -- | How many expansions one outermost use can cause.
    expansions :: Int,
    -- | How big a term can be, by 'size'.
    nodes :: Int
  }

-- | The limits the options set.
limitsOf :: Options -> Limits
limitsOf o = Limits {depth = o.maxDepth, expansions = o.maxExpansions, nodes = o.maxNodes}

-- | Where names bind: binders and top-level definitions, as the walk
-- reports them. Clause bodies are in the module, so their binders are
-- in it too.
bindingSpans :: [Event] -> Set SourcePlace
bindingSpans events =
  Set.fromList
    [ p
    | Event {what = NameEvent role n} <- events,
      binds role,
      Just p <- [sourcePlace (getLocA n)]
    ]
  where
    binds role = case role of
      Defines -> True
      Binds -> True
      _ -> False

-- * Expanding

-- | The declarations with the uses expanded, and the errors found.
data Rewritten = Rewritten
  { decls :: [LHsDecl GhcPs],
    diagnostics :: [Diagnostic],
    -- | The type names resolved during expansion, to compare with GHC.
    resolved :: [Resolved],
    -- | The names of this module's clauses to check for capture after
    -- renaming. See Note [Captured names] in "Macrame.Internal.Capture".
    recorded :: [Recorded],
    -- | The names the lines of the module define at top level, each
    -- with the first line in the source that does, to refine
    -- t'UnknownType' and t'ResolutionMismatch'. Lines inside a quotation
    -- don't count.
    generated :: Map DefinedName SrcSpan,
    -- | Where stand-ins are. See Note [Stand-ins].
    standIns :: [SrcSpan]
  }

-- | Expand the outermost uses given, and put the results in the
-- declarations. The held uses (the set) and the uses that can't be
-- expanded get stand-ins. The uses written in field types of the
-- declarations descOf reads go first. See Note [Expansion] and
-- Note [Stand-ins].
expandModule :: ExpandEnv -> [Sorted] -> Set RealSrcSpan -> [LHsDecl GhcPs] -> Rewritten
expandModule env uses held ds =
  Rewritten
    { decls = rewrite replacements ds,
      diagnostics =
        map
          (generatedType (moduleName env.here) generated)
          ( [d | (_, Failed d) <- outcomes]
              -- Once per declaration, however many uses read it.
              ++ concatMap toList (Map.elems (Map.fromList undescribed))
          )
          ++ mismatches,
      resolved = concatMap (\(_, x) -> x.resolved) expanded,
      recorded = concatMap (\(_, x) -> x.ownLandings) expanded,
      generated,
      standIns = [RealSrcSpan r Strict.Nothing | r <- Set.toList standIns]
    }
  where
    fieldSpans =
      Set.fromList [r | Described cs <- Map.elems env.descriptions, r <- cs.fieldUses]
    inField s = case s.term.at of
      RealSrcSpan r _ -> Set.member r fieldSpans
      UnhelpfulSpan _ -> False
    (fields, others) = partition inField uses
    first = [(s, expandUse env Set.empty s) | s <- fields]
    failed =
      Set.fromList
        [ r
        | (s, Expanded {outcome = Failed _}) <- first,
          RealSrcSpan r _ <- [s.term.at]
        ]
    expanded = first ++ [(s, expandUse env failed s) | s <- others]
    outcomes = [(s, x.outcome) | (s, x) <- expanded]
    undescribed = [(o, d) | (_, BadDeclaration o d) <- outcomes]
    abandoned =
      Set.fromList [r | (s, Abandoned) <- outcomes, RealSrcSpan r _ <- [s.term.at]]
    standIns = held <> abandoned
    replacements =
      Map.fromList
        [ (r, replacement s (erase x))
        | (s, Done x) <- outcomes,
          RealSrcSpan r _ <- [s.term.at]
        ]
        <> Map.fromSet (const StandIn) standIns
    -- The uses that expanded: the field uses, then the others in module
    -- order. Field uses are types, not lines, so the first line that
    -- defines a name is the first in the source. Only uses define
    -- names: hand-written definitions never count.
    done = [(s, x) | (s, x@Expanded {outcome = Done _}) <- expanded]
    quotations = declQuotations ds
    roots = map rootOf done
    rootOf (s, x) =
      Root
        { at = s.term.at,
          expanded = x,
          enclosing = [q | q <- quotations, s.term.at `isSubspanOf` q]
        }
    -- A use sees the lines of the module and of the quotations around it.
    sees s v = v.at /= s.at && maybe True (`elem` s.enclosing) (scope v)
    generated =
      Map.fromListWith
        (\_ old -> old)
        [ (d, v.at)
        | v <- roots,
          Nothing <- [scope v],
          d <- Set.toList v.expanded.defined
        ]
    -- See Note [Expansion].
    mismatches =
      [ GeneratedNameMismatch
          MkGeneratedNameMismatch
            { at = s.at,
              name = r.name,
              resolvedTo = toGlobal r.entity,
              generatedAt = v.at,
              generatedIn = maybe ModuleLine (const QuotationLine) (scope v),
              inModule = moduleName env.here,
              writtenIn = moduleName r.writtenIn
            }
      | s <- roots,
        r <- nubOrdOn definedName s.expanded.resolvedNames,
        v : _ <- [[v | v <- roots, sees s v, clashes r v.expanded]]
      ]
    definedName r = DefinedName (spellingOf (rdrNameOcc r.name)) r.nameClass
    clashes r y = Set.member (definedName r) $ case r.kind of
      NameReference -> y.clashing
      UpdateLabel -> y.fields

-- | A use that expanded, with the [d| |] quotations around it.
data Root = Root
  { -- | Where the use is.
    at :: SrcSpan,
    -- | What expanding it gave.
    expanded :: Expanded,
    -- | The quotations around the use.
    enclosing :: [SrcSpan]
  }

-- | The innermost quotation around a use: where the names its line
-- defines count. Nothing at the top level of the module.
scope :: Root -> Maybe SrcSpan
scope r = listToMaybe [q | q <- r.enclosing, all (q `isSubspanOf`) r.enclosing]

-- | An t'UnknownType' for a type that a line of this module generates,
-- with the line. The map has the types the lines generate. A
-- name written with another module's name is never refined.
generatedType :: ModuleName -> Map DefinedName SrcSpan -> Diagnostic -> Diagnostic
generatedType here gen d = case d of
  UnknownType p
    | NotDeclared <- p.reason,
      ours p.name,
      Just at <- Map.lookup (DefinedName (spellingOf (rdrNameOcc p.name)) Type) gen ->
        UnknownType
          MkUnknownType
            { reported = p.reported,
              name = p.name,
              reason = GeneratedByMacro at
            }
  _ -> d
  where
    ours n = case n of
      Unqual _ -> True
      Qual m _ -> m == here
      _ -> False

-- | Whether a defined name is a field.
isField :: OccName -> Bool
isField = isJust . fieldOcc_maybe

-- | The spelling of a name, to compare.
spellingOf :: OccName -> LexicalFastString
spellingOf = LexicalFastString . occNameFS

-- * Rewriting

{- Note [Stand-ins]

A use that is not expanded gets a stand-in: the value suspendedMacroUse
in an expression, the type SuspendedMacroUse in a type (both private,
in Macrame.Internal.Sorts, written as original names like the stub's
constructor), nothing for a line. Three kinds of use get one:

- a held use: it expands or names a suspended macro (see
  Note [Suspension] in "Macrame.Internal.Signature");
- a use whose check was blocked: a tag whose shape names something GHC
  will reject, or an imported macro whose signature names a type of
  this module with such a field;
- an abandoned use: expansion met a macro that is not in the table (a
  suspended one, reached through the description of a type whose field
  type holds a held use).

Every one of them involves a suspended macro. A macro is suspended only
for a name not in scope or ambiguous, and GHC's renamer usually reports
that (the exceptions are below). So the module usually stops at the
renamer, and only the renamer sees a stand-in. It accepts them wherever a use can stand, kind positions
without DataKinds, deriving clauses, contexts and the whole head of an
instance included: a named type is accepted in a kind where () is not.
GHC prints no warnings for a module with errors, so a stand-in that
drops the arguments gives no unused-variable warning. A dropped line
defines nothing, so GHC may report references to the types it would
have defined; references to its values are deferred to the
typechecker, which never runs.

Wrong kinds and cycles of synonyms are the plugin's own errors, not
suspensions: GHC would typecheck the declarations before the bad
signature and report the stand-ins in them (a field with a deriving
clause, two instance heads of one class, deriving via). The names that
caused a suspension are compared with GHC at their group after
renaming, or at the last group of a segment where an expansion
generates a splice (Note [Checking with GHC] and
Note [Generated splices] in "Macrame.Internal.Resolve"). If the module
still typechecks, the typechecker hook reports any suspending name the
plugin found ambiguous: GHC's group saw fewer candidates than the
plugin's segment, so nothing reported it. Then, if a stand-in is left, it
reports the stand-in (SuspendedUseCompiled): a stand-in is never
compiled silently.

Limits:

- a splice around a stand-in could run before GHC reports the name. The
  splice hook reports the names first and stops the module: see
  Note [Splices] in "Macrame.Internal.Plugin";
- a use before a generated splice is in an earlier group of its
  segment, which GHC typechecks before the names are compared: if the
  typechecker rejects the stand-in, GHC's error comes first.
-}

-- | A use's result, as syntax.
data Replacement
  = -- | For a use in an expression.
    AsExpr (LHsExpr GhcPs)
  | -- | For a use in a type.
    AsTy (LHsType GhcPs)
  | -- | For a line.
    AsDecls [LHsDecl GhcPs]
  | -- | For a use that is not expanded: the private value or type,
    -- nothing for a line. See Note [Stand-ins].
    StandIn

-- | The result of a use, written where the use was. Parenthesised
-- unless an atom, so any result stands as one term.
replacement :: Sorted -> Term -> Replacement
replacement s x = case s.result of
  ReturnsDecls -> maybe failed AsDecls (writeDecls x)
  Returns _ -> case s.term.node of
    Use u | AsType <- u.written -> maybe failed AsTy (asOneType x)
    _ -> maybe failed AsExpr (asOneExpr x)
  where
    failed = pprPanic "Macrame.Internal.Expand.replacement" (pprTerm x)

-- | Put the results and the stand-ins in place of the uses, by the
-- use's location. Any other use is left as written, with what is
-- inside it. A line's declarations are not rewritten again: they hold
-- no use. Each list of declarations is regrouped.
rewrite :: forall a. (Data a) => Map RealSrcSpan Replacement -> a -> a
rewrite rs x
  | Just Refl <- eqT @a @[LHsDecl GhcPs] = regroupDecls (concatMap decl x)
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = case exprUse x of
      Just u -> case lookupAt u.at of
        Just (AsExpr e) -> e
        Just StandIn -> standInExpr u.at
        _ -> x
      Nothing -> gmapT (rewrite rs) x
  | Just Refl <- eqT @a @(LHsType GhcPs) = case typeUse x of
      Just u -> case lookupAt u.at of
        Just (AsTy ty) -> ty
        Just StandIn -> standInTy u.at
        _ -> x
      Nothing -> gmapT (rewrite rs) x
  | noSyntaxInside x = x
  | otherwise = gmapT (rewrite rs) x
  where
    lookupAt s = case s of
      RealSrcSpan r _ -> Map.lookup r rs
      UnhelpfulSpan _ -> Nothing
    decl d = case lookupAt . (.at) =<< lineUse d of
      Just (AsDecls ds) -> map (Sourced Generated) ds
      Just StandIn -> []
      _ -> [Sourced Written (rewrite rs d)]

-- | The stand-in for a use in an expression, at the use. See
-- Note [Stand-ins].
standInExpr :: SrcSpan -> LHsExpr GhcPs
standInExpr at = L (noAnnSrcSpan at) (HsVar noExtField (L (noAnnSrcSpan at) standInValue))

-- | The stand-in for a use in a type, at the use.
standInTy :: SrcSpan -> LHsType GhcPs
standInTy at =
  L (noAnnSrcSpan at) (HsTyVar noAnn NotPromoted (L (noAnnSrcSpan at) standInType))

-- * Internal

-- | What a use expands to.
data Outcome
  = Done Term
  | -- | Something in it can't be expanded yet. See Note [Expansion].
    Abandoned
  | Failed Diagnostic
  | -- | It reads a declaration whose field types don't read: the
    -- declaration and the errors.
    BadDeclaration OccName (NonEmpty Diagnostic)

-- | What a root use gives. The lists are in order.
data Expanded = Expanded
  { outcome :: Outcome,
    resolved :: [Resolved],
    landed :: [Landed],
    -- | For declarations: the names they define at top level.
    defined :: Set DefinedName,
    -- | Those of 'defined' that a reference can clash with: without
    -- field selectors, not the fields.
    clashing :: Set DefinedName,
    -- | The fields of 'defined'.
    fields :: Set DefinedName,
    -- | Names of this module's clauses that landed as values. Empty
    -- unless done.
    ownLandings :: [Recorded],
    -- | References to an entity still in the result. Empty unless done.
    resolvedNames :: [ResolvedName]
  }

-- | A use that can't be expanded, with nothing done.
noExpansion :: Expanded
noExpansion =
  Expanded
    { outcome = Abandoned,
      resolved = [],
      landed = [],
      defined = Set.empty,
      clashing = Set.empty,
      fields = Set.empty,
      ownLandings = [],
      resolvedNames = []
    }

-- | Expand a use, as a root. The set has the field uses that failed as
-- roots. A use whose result is declarations is expanded twice: first
-- to learn the names it defines, which then stay as written. See
-- Note [Expansion].
expandUse :: ExpandEnv -> Set RealSrcSpan -> Sorted -> Expanded
expandUse env failed s = case s.result of
  ReturnsDecls -> case once NotResolving of
    Expanded {outcome = Done x} ->
      let decls = writeDecls (erase x)
          ds = maybe Set.empty (definedBy definedNames) decls
          two = once (Resolving ds)
          fields = maybe Set.empty (definedBy (filter isField . definedNames)) decls
          clashing = case env.selectors of
            WithSelectors -> ds
            WithoutSelectors -> ds `Set.difference` fields
       in two {defined = ds, clashing, fields}
    one -> one
  Returns _ -> once (Resolving Set.empty)
  where
    t = s.term
    landing = case t.node of
      Use u
        | ReturnsDecls <- s.result -> Nothing
        | AsType <- u.written -> Just TypeLanding
        | otherwise -> Just ValueLanding
      _ -> Nothing
    once resolving = case t.node of
      Use u -> case u.macro.referent of
        -- Checked uses always have one.
        Nothing -> noExpansion
        Just e ->
          let (r, p) = run (root landing t) (start resolving (toGlobal e)) noProgress
              outcome = outcomeOf p r
              landings = reverse p.landings
              -- Names in dropped code don't count.
              kept x =
                let es = resolvedIn (erase x)
                 in filter (\n -> Set.member n.entity es)
           in Expanded
                { outcome,
                  resolved = reverse p.typeNames,
                  landed = landings,
                  defined = Set.empty,
                  clashing = Set.empty,
                  fields = Set.empty,
                  ownLandings = case outcome of
                    Done _ -> Map.elems p.ownRecords
                    _ -> [],
                  resolvedNames = case outcome of
                    Done x ->
                      kept x (Set.toList p.codeNames ++ mapMaybe referenceOf landings)
                    _ -> []
                }
      _ -> pprPanic "Macrame.Internal.Expand.expandUse" (pprTerm t)
    outcomeOf p r = case r of
      Right x -> case markersIn (erase x) of
        n : _ | Just a <- Map.lookup n p.ambiguities -> Failed (ambiguous a)
        _ -> Done x
      Left Unexpandable -> Abandoned
      Left (Stopped d) -> Failed d
      Left (Undescribed o ds) -> BadDeclaration o ds
    start resolving g =
      Context
        { env,
          outermost = g,
          active = [],
          depth = 0,
          place = InModule,
          failedFields = failed,
          resolving
        }

-- | The error for an ambiguous name left in a result: at its use, with
-- the chain when it was made a marker, quoting the name where it was
-- written.
ambiguous :: Ambiguity -> Diagnostic
ambiguous a = case (reverse a.frames, fmap toGlobal a.among) of
  (r : inner, x :| y : ys) ->
    AmbiguousName
      MkAmbiguousName
        { expansion =
            Expansion
              { line = Just ClauseLine {text = quote, at = a.writtenAt},
                inner = reverse inner,
                use = r
              },
          name = a.name,
          inModule = moduleName a.inModule,
          candidates = Alternatives x (y :| ys)
        }
  -- A marker is made inside a use, for two candidates or more.
  _ -> pprPanic "Macrame.Internal.Expand.ambiguous" (ppr a.name)
  where
    quote = snippet a.clauseText a.writtenAt (ppr a.name)

-- | Join a @:@ chain whose tail became a list: @x : [a]@ is @[x, a]@,
-- and @x : (y : t)@ is @x : y : t@. Any other tail stays.
--
-- The tail's metadata is dropped: it belongs to the tail, which is
-- gone, as in matching @p : ps@.
normalise :: Term -> Term
normalise t = case t.node of
  ConsChain xs tl -> case tl.node of
    List ys -> t {node = List (toList xs ++ ys)}
    ConsChain ys tl' -> normalise t {node = ConsChain (xs <> ys) tl'}
    _ -> t
  _ -> t

-- | Why expansion stopped.
data Stop
  = -- | Something can't be expanded yet. See Note [Expansion].
    Unexpandable
  | Stopped Diagnostic
  | -- | A declaration descOf can't read: its name and the errors.
    Undescribed OccName (NonEmpty Diagnostic)

-- | Where expansion is now.
data Context = Context
  { env :: ExpandEnv,
    -- | The macro of the outermost use. The size limits are for it.
    outermost :: Global,
    -- | The uses being expanded, innermost first. The last is the root.
    active :: [Active],
    -- | The length of 'active'.
    depth :: !Int,
    -- | Where the term being expanded is written.
    place :: Place,
    -- | The field uses that failed as roots. See Note [Expansion].
    failedFields :: Set RealSrcSpan,
    -- | Whether names of bodies are resolved, and the names the
    -- outermost use defines. See Note [Expansion].
    resolving :: Resolving
  }

-- | Where a term is written, for a quoted line.
data Place
  = -- | In the module: nothing to quote.
    InModule
  | -- | In a clause, with the text its offsets point into.
    InClause (Maybe String)

-- | A use being expanded.
data Active = Active
  { frame :: Frame,
    macro :: Entity,
    arguments :: [Term],
    -- | The size of each argument.
    sizes :: [Int]
  }

-- | What one outermost use has done so far.
data Progress = Progress
  { -- | The expansions it caused.
    count :: !Int,
    -- | The type names it resolved, last first.
    typeNames :: [Resolved],
    nextFresh :: !FreshCount,
    -- | The identifiers that landed, last first.
    landings :: [Landed],
    -- | The ambiguous names made markers, by number.
    ambiguities :: Map Int Ambiguity,
    nextMarker :: !Int,
    -- | The names of this module's clauses that landed as values. The
    -- first record of a name, location and place written wins.
    ownRecords :: Map OwnKey Recorded,
    -- | The names of code that were found where they were written.
    codeNames :: Set ResolvedName
  }

-- | A name of this module's clauses: its spelling, where its code
-- landed and where it was written.
data OwnKey = OwnKey
  { spelling :: LexicalFastString,
    landedIn :: RealSrcSpan,
    writtenAt :: SourcePlace
  }
  deriving (Eq, Ord)

-- | An ambiguous name, made a marker, and where expansion was then.
data Ambiguity = Ambiguity
  { name :: RdrName,
    writtenAt :: SrcSpan,
    -- | The text of the clause it is written in.
    clauseText :: Maybe String,
    inModule :: Module,
    among :: NonEmpty Entity,
    -- | The uses being expanded, innermost first.
    frames :: [Frame]
  }

-- | No progress yet.
noProgress :: Progress
noProgress =
  Progress
    { count = 0,
      typeNames = [],
      nextFresh = FreshCount 1,
      landings = [],
      ambiguities = Map.empty,
      nextMarker = 0,
      ownRecords = Map.empty,
      codeNames = Set.empty
    }

-- | Expansion: where it is, what it has done, and a way to stop.
newtype Expanding a = Expanding (Context -> Progress -> (Either Stop a, Progress))

instance Functor Expanding where
  fmap = liftM

instance Applicative Expanding where
  pure x = Expanding (\_ n -> (Right x, n))
  (<*>) = ap

instance Monad Expanding where
  Expanding m >>= k = Expanding $ \c n -> case m c n of
    (Left s, n') -> (Left s, n')
    (Right x, n') -> run (k x) c n'

-- | Run expansion.
run :: Expanding a -> Context -> Progress -> (Either Stop a, Progress)
run (Expanding m) = m

-- | Where expansion is.
context :: Expanding Context
context = Expanding (\c n -> (Right c, n))

-- | Run somewhere else.
local :: (Context -> Context) -> Expanding a -> Expanding a
local f act = Expanding (run act . f)

-- | Stop expanding the outermost use.
stop :: Stop -> Expanding a
stop s = Expanding (\_ n -> (Left s, n))

-- | How a use is entered: 'nested' or 'atRoot'.
type Enter = forall a. Active -> Expanding a -> Expanding a

-- | Expand inside a use met in a body: one frame more.
nested :: Active -> Expanding a -> Expanding a
nested a = local (\c -> c {active = a : c.active, depth = c.depth + 1})

-- | Expand inside a root use: a new chain, in the module.
atRoot :: Active -> Expanding a -> Expanding a
atRoot a = local (\c -> c {active = [a], depth = 1, place = InModule})

-- | Expand a clause's body.
inClause :: Clause -> Expanding a -> Expanding a
inClause cl = local (\c -> c {place = InClause cl.source})

-- | Stop with an error at a term: the chain, and the term quoted if it
-- is written in a clause. See Note [Expansion].
failAt :: Term -> (Expansion -> Diagnostic) -> Expanding a
failAt t = failAtSpan t.at (pprTerm t)

-- | Stop with an error: the chain, and the code at the span quoted if it
-- is written in a clause. The text is for when there is no source.
failAtSpan :: SrcSpan -> SDoc -> (Expansion -> Diagnostic) -> Expanding a
failAtSpan at written k = do
  c <- context
  case reverse (map (.frame) c.active) of
    r : inner ->
      stop . Stopped $ k Expansion {line = quoted c, inner = reverse inner, use = r}
    [] -> pprPanic "Macrame.Internal.Expand.failAtSpan" (text "no use")
  where
    quoted c = case c.place of
      InModule -> Nothing
      InClause s -> Just ClauseLine {text = snippet s at written, at}

-- | The bindings with the placeholders of a clause added, numbered on
-- from the last fresh name. See Note [Name bindings] in "Macrame.Internal.Names".
named :: Module -> SrcSpan -> Bindings -> NameBindings -> Expanding Bindings
named here at b ns = do
  count <- Expanding (\_ k -> (Right k.nextFresh, k))
  case buildNames here at count b ns of
    Right r -> Expanding (\_ k -> (Right r.bindings, k {nextFresh = r.next}))
    Left f -> failAtSpan f.at f.written f.report

-- | Stop with MacroExpansionTooLarge at a use.
tooLarge :: Term -> SizeLimit -> Expanding a
tooLarge t l = do
  c <- context
  failAt t $ \e ->
    MacroExpansionTooLarge
      MkMacroExpansionTooLarge {expansion = e, macro = c.outermost, limit = l}

-- | Stop if the chain is deeper than the limit.
checkDepth :: Term -> Expanding ()
checkDepth t = do
  c <- context
  let l = c.env.limits.depth
  when (c.depth > l) . failAt t $ \e ->
    MacroExpansionTooDeep MkMacroExpansionTooDeep {expansion = e, limit = l}

-- | Count one expansion, and stop if there are too many.
countExpansion :: Term -> Expanding ()
countExpansion t = do
  c <- context
  n <- Expanding (\_ k -> (Right (k.count + 1), k))
  let l = c.env.limits.expansions
  if n > l
    then tooLarge t (TooManyExpansions l)
    else Expanding (\_ k -> (Right (), k {count = n}))

-- | Keep a type name resolved during expansion.
recordType :: Resolved -> Expanding ()
recordType r = Expanding (\_ k -> (Right (), k {typeNames = r : k.typeNames}))

-- | A body with its local binders renamed, numbered on from the last
-- fresh name.
renamed :: Term -> Expanding Renaming
renamed t = Expanding $ \c k ->
  let r = renameLocals c.env.typeArguments k.nextFresh t
   in (Right r, k {nextFresh = r.next})

-- | A renamed body, with its names looked up where it was written: see
-- Note [Names resolved where they are written] in
-- "Macrame.Internal.References". Ambiguous names of code become
-- markers.
resolvedBody :: Entity -> SrcSpan -> Clause -> Renaming -> Expanding Term
resolvedBody e at cl r = do
  c <- context
  case c.resolving of
    NotResolving -> pure r.term
    resolving
      | LookedUpIn refs <- cl.references, Map.null refs -> pure r.term
      | otherwise -> do
          first <- Expanding (\_ k -> (Right k.nextMarker, k))
          let env =
                ResolveEnv
                  { exclusions = exclusionsOf r.scoping c.env.binders,
                    names = cl.references,
                    resolving,
                    clauseText = cl.source,
                    writtenIn = e.home,
                    landsAt = at
                  }
              done = resolveBody env first r.term
          -- Recorded in order, they get the numbers resolveBody gave.
          traverse_ (recordAmbiguity . ambiguityOf) done.hits
          traverse_ recordOwn done.ownLandings
          Expanding $ \_ k ->
            ( Right (),
              k {codeNames = foldr Set.insert k.codeNames done.resolvedNames}
            )
          pure done.term
  where
    ambiguityOf h =
      Ambiguity
        { name = h.name,
          writtenAt = h.writtenAt,
          clauseText = cl.source,
          inModule = e.home,
          among = h.among,
          frames = []
        }

-- | Keep an ambiguous name, with the chain of uses now, and give the
-- number of its marker.
recordAmbiguity :: Ambiguity -> Expanding Int
recordAmbiguity a = do
  c <- context
  let a' = a {frames = map (.frame) c.active}
  Expanding $ \_ k ->
    ( Right k.nextMarker,
      k
        { ambiguities = Map.insert k.nextMarker a' k.ambiguities,
          nextMarker = k.nextMarker + 1
        }
    )

-- | Keep a name of this module's clauses that landed as a value, with
-- the chain of uses now. See Note [Captured names] in
-- "Macrame.Internal.Capture".
recordOwn :: OwnLanding -> Expanding ()
recordOwn o = case sourcePlace o.written.at of
  Just w -> do
    c <- context
    let x = Recorded {landing = o, chain = map (.frame) c.active}
        key =
          OwnKey
            { spelling = spellingOf (rdrNameOcc o.name),
              landedIn = o.landedIn,
              writtenAt = w
            }
        keep k = k {ownRecords = Map.insertWith (\_ old -> old) key x k.ownRecords}
    Expanding (\_ k -> (Right (), keep k))
  Nothing -> pure ()

-- | An identifier that lands at the location given, decided: see
-- Note [Names resolved where they are written] in
-- "Macrame.Internal.References". One already decided stays.
decide :: Landing -> SrcSpan -> Identifier -> Expanding Identifier
decide l at i = case i.meaning of
  Decided _ -> pure i
  m -> do
    c <- context
    traverse_ recordOwn (capturable c.resolving l at i)
    case landingChoice c.resolving l i of
      Emit r o -> landed l i r o
      Mark among -> do
        n <- recordAmbiguity (ambiguityOf m among)
        landed l i (marker n (occNameSpace (rdrNameOcc i.name))) Marked
  where
    ambiguityOf m among =
      Ambiguity
        { name = i.name,
          writtenAt = maybe i.at (.writtenAt) (answersOf m),
          clauseText = (.clauseText) =<< answersOf m,
          inModule = i.writtenIn,
          among,
          frames = []
        }
    answersOf m = case m of
      LookedUp a -> Just a
      _ -> Nothing

-- | Record that an identifier landed, and give it the name to write.
landed :: Landing -> Identifier -> RdrName -> LandedAs -> Expanding Identifier
landed l i r o = do
  let x =
        Landed
          { from = i.from,
            writtenIn = i.writtenIn,
            name = i.name,
            landing = l,
            landedAt = i.at,
            outcome = o
          }
  Expanding (\_ k -> (Right (), k {landings = x : k.landings}))
  pure (withMeaning (Decided r) i)

-- | The identifiers of a term that lands, decided. A term bound to a
-- head variable lands where the variable is.
land :: Maybe Landing -> Term -> Expanding Term
land landing t = case landing of
  Nothing -> pure t
  Just l -> do
    env <- (.env) <$> context
    let go = land (Just l)
        asType = land (Just TypeLanding)
    n <- case t.node of
      Ident i -> Ident <$> decide l t.at i
      List xs -> List <$> traverse go xs
      Tuple a b cs -> Tuple <$> go a <*> go b <*> traverse go cs
      App f xs -> App <$> go f <*> traverse go xs
      ConsChain xs tl -> ConsChain <$> traverse go xs <*> go tl
      Annotated e ty -> Annotated <$> go e <*> asType ty
      TypeForm x -> TypeForm <$> asType x
      Code c ->
        (\hs -> Code (withHoles hs c))
          <$> traverse
            (\(i, h) -> Hole h.site <$> landHole env c i h h.term)
            (zip [0 ..] c.holes)
      n -> pure n
    pure t {node = n}

-- | A term at a hole of code, decided where the hole is.
landHole :: ExpandEnv -> Code -> Int -> Hole -> Term -> Expanding Term
landHole env c i h x = case h.site of
  SpreadSite ConstructorElements -> declaring x
  SpreadSite FieldElements -> declaring x
  _ -> land (holeLanding env c i h) x
  where
    -- Constructors and fields a spread declares bind; their types are
    -- types.
    declaring t = case t.node of
      List xs -> (\ys -> t {node = List ys}) <$> traverse declared xs
      _ -> pure t
    declared t = case t.node of
      Node tg [n, fs] -> (\a b -> t {node = Node tg [a, b]}) <$> binder n <*> fields fs
      Annotated l ty -> (\a b -> t {node = Annotated a b}) <$> binder l <*> asType ty
      _ -> pure t
    fields t = case t.node of
      List xs -> (\ys -> t {node = List ys}) <$> traverse field xs
      _ -> pure t
    field t = case t.node of
      Annotated l ty -> (\a b -> t {node = Annotated a b}) <$> binder l <*> asType ty
      _ -> asType t
    binder = land (Just BinderLanding)
    asType = land (Just TypeLanding)

-- | Where a term at a hole of code lands. A name at a binder binds,
-- except the method binder of an instance, which names the class's
-- method.
holeLanding :: ExpandEnv -> Code -> Int -> Hole -> Maybe Landing
holeLanding env c i h = case h.site of
  ExprSite -> Just ValueLanding
  TypeSite -> Just TypeLanding
  PatternSite -> Just BinderLanding
  NameSite -> atName
  OperatorSite -> atName
  SpreadSite ExprElements -> Just ValueLanding
  SpreadSite TypeElements -> Just TypeLanding
  SpreadSite PatternElements -> Just BinderLanding
  SpreadSite _ -> Nothing
  LoopSite _ -> Nothing
  LineSite -> Nothing
  where
    atName
      | isMethod = Just MemberLanding
      | binderSite env h = Just BinderLanding
      | otherwise = case Map.lookup i (placeholderSpaces c) of
          Just ns | isTcClsNameSpace ns || isTvNameSpace ns -> Just TypeLanding
          _ -> Just ValueLanding
    isMethod = maybe False (`Set.member` methodBinderSpans c) (sourcePlace h.term.at)

-- | Stop if a term of this size is too big.
checkNodes :: Term -> Int -> Expanding ()
checkNodes t n = do
  c <- context
  let l = c.env.limits.nodes
  when (n > l) (tooLarge t (TooManyNodes l))

-- | A use, as a root: its arguments first, then the use. Its result
-- lands as given.
root :: Maybe Landing -> Term -> Expanding Term
root landing t = case t.node of
  Use u -> do
    ms <- traverse (onFields argument) t.metadata
    args <- traverse argument u.arguments
    apply landing atRoot t.at t {metadata = ms} (useWithArguments args u)
  _ -> argument t

-- | A term in an argument: each use in it is a root. Where it lands is
-- known only once it is bound.
argument :: Term -> Expanding Term
argument t = case t.node of
  Use _ -> root Nothing t
  _ -> do
    ms <- traverse (onFields argument) t.metadata
    n <- parts argument t.node
    pure (normalise t {metadata = ms, node = n})

-- | Expand a use whose arguments are done: check it, pick a clause and
-- instantiate its body, or read the declaration for descOf. The code
-- gets the location given, the result lands as given. See
-- Note [Expansion].
apply ::
  Maybe Landing ->
  Enter ->
  SrcSpan ->
  Term ->
  Use ->
  Expanding Term
apply landing enter at t u = do
  c <- context
  case u.macro.referent of
    Just e
      | e == descOfEntity -> describe enter t u
      | Just cs <- Map.lookup e c.env.table ->
          entering enter cs.macro e t u $ case firstMatch cs.clauses u.arguments of
            Nothing -> failAt t $ \x ->
              NoMatchingMacroClause
                MkNoMatchingMacroClause {expansion = x, macro = cs.macro}
            Just (b, cl) -> inClause cl $ do
              r <- renamed cl.body
              b' <- named c.env.here at b cl.names
              body <- resolvedBody e at cl r
              instantiate landing at b' body
    _ -> stop Unexpandable

-- | Expand a use of descOf whose argument is done: the description of
-- the type it names, instantiated at the type name. If a field use of
-- that type failed as a root, the use is left alone with no message:
-- the field use reported its error. See Note [Expansion].
describe :: Enter -> Term -> Use -> Expanding Term
describe enter t u = case u.arguments of
  [a] | Ident i <- a.node -> do
    c <- context
    te <- case i.referent of
      -- Filled by the check: a type of this module.
      Just e
        | i.writtenIn == c.env.here,
          e.home == c.env.here,
          isTcOcc e.occ ->
            pure e
      _ -> enter (activeOf descG descOfEntity t u) (arriving t i)
    case Map.lookup te.occ c.env.descriptions of
      Just (Described cs)
        | any (`Set.member` c.failedFields) cs.fieldUses -> stop Unexpandable
        | otherwise ->
            entering enter descG descOfEntity t u $
              inModule . fmap (dataDescTerm i.at a) $
                instantiate Nothing i.at Map.empty cs.term
      Just (Undescribable ds) -> stop (Undescribed te.occ ds)
      -- The referent is a type that is read: one this module declares
      -- and descOf accepts, and the module is described whenever it or
      -- a body it loads names descOf.
      Nothing -> pprPanic "Macrame.Internal.Expand.describe" (ppr te.occ)
  -- A Con term is a name; anything else can't be described.
  _ -> stop Unexpandable
  where
    descG = toGlobal descOfEntity
    inModule = local (\x -> x {place = InModule})

-- | The type a name that arrives during expansion names. A name
-- written in another module is not resolved. Errors at the descOf
-- use, with the chain.
arriving :: Term -> Identifier -> Expanding Entity
arriving t i = do
  c <- context
  if i.writtenIn /= c.env.here
    then failAt t $ \x ->
      NotLocalType
        MkNotLocalType
          { reported = InExpansion x,
            name = i.name,
            reason = WrittenElsewhere (moduleName i.writtenIn)
          }
    else do
      let r = c.env.typeName (L (noAnnSrcSpan i.at) i.name)
      recordType r.resolved
      either (\k -> failAt t (k . InExpansion)) pure (typeVerdict i.name r.verdict)

-- | Run the expansion of a use, as the macro given: one frame more, the
-- checks of Note [Expansion], then the use's metadata after the
-- result's.
entering ::
  Enter ->
  Global ->
  Entity ->
  Term ->
  Use ->
  Expanding Term ->
  Expanding Term
entering enter g e t u body = do
  c <- context
  let here = activeOf g e t u
      again = any (repeats here) c.active
  enter here $ do
    when again . failAt t $ \x ->
      MacroCycle MkMacroCycle {expansion = x, macro = g}
    checkDepth t
    countExpansion t
    traverse_ (checkNodes t) here.sizes
    r <- body
    let r' = r {metadata = r.metadata ++ t.metadata}
    checkNodes t (size r')
    pure r'

-- | A use about to be expanded, as the macro given.
activeOf :: Global -> Entity -> Term -> Use -> Active
activeOf g e t u =
  Active
    { frame = Frame {macro = g, at = t.at},
      macro = e,
      arguments = u.arguments,
      sizes = map size u.arguments
    }

-- | Whether a use repeats another: the same macro, identical arguments.
repeats :: Active -> Active -> Bool
repeats a b =
  a.macro == b.macro
    && a.sizes == b.sizes
    && and (zipWith identical a.arguments b.arguments)

-- | The first clause that matches, and what it binds.
firstMatch :: NonEmpty Clause -> [Term] -> Maybe (Bindings, Clause)
firstMatch cs args =
  listToMaybe [(b, c) | c <- toList cs, Just b <- [matchHead c.patterns args]]

-- | A body with its head variables replaced, its uses expanded and its
-- code at the location given. The identifiers that land are decided,
-- where the landing given says. See Note [Expansion].
instantiate :: Maybe Landing -> SrcSpan -> Bindings -> Term -> Expanding Term
instantiate landing at b t = do
  ms <- traverse (onFields (instantiate Nothing at b)) t.metadata
  case t.node of
    -- The bound term as it is, with the variable's metadata after its
    -- own.
    Bound v -> do
      x <- land landing (bound b v)
      pure x {metadata = x.metadata ++ ms}
    Use u -> do
      args <- traverse (instantiate Nothing at b) u.arguments
      let u' = useWithArguments args (useWithMacro (macroOf u.macro) u)
      apply landing nested at t {metadata = ms} u'
    Loop l -> do
      copies <- runLoop landing at b l
      pure Term {at, metadata = ms, node = List copies}
    Unchecked _ -> pprPanic "Macrame.Internal.Expand.instantiate" (pprTerm t)
    Code c -> do
      env <- (.env) <$> context
      traverse_ (notAName env) c.holes
      hs <- traverse (codeHole env c) (zip [0 ..] c.holes)
      let relocated = relocateCode (nameAt env c.writtenIn at) (removeBufSpan at)
      pure
        Term
          { at,
            metadata = ms,
            node = Code (relocated (withHoles hs c))
          }
    List xs -> do
      ys <- spliced xs
      pure Term {at, metadata = ms, node = List ys}
    Tuple x y zs -> do
      parts' <- spliced (x : y : zs)
      pure $ case parts' of
        [] -> Term {at, metadata = ms, node = Unit}
        [one] -> one {metadata = one.metadata ++ ms}
        p : q : rs -> Term {at, metadata = ms, node = Tuple p q rs}
    App f xs -> do
      f' <- go f
      ys <- spliced (toList xs)
      pure $ case ys of
        [] -> f' {metadata = f'.metadata ++ ms}
        y : ys' -> Term {at, metadata = ms, node = App f' (y :| ys')}
    -- Decided before it moves: the answers keep where it was written.
    Ident i -> do
      env <- (.env) <$> context
      i' <- maybe (pure i) (\l -> decide l at i) landing
      let at' = nameAt env i.writtenIn at i.at
      pure Term {at = at', metadata = ms, node = Ident (identifierAt at' i')}
    Annotated e ty -> do
      e' <- go e
      ty' <- instantiate (Just TypeLanding) at b ty
      pure Term {at, metadata = ms, node = Annotated e' ty'}
    TypeForm x -> do
      x' <- instantiate (Just TypeLanding) at b x
      pure Term {at, metadata = ms, node = TypeForm x'}
    -- The fields of a node land where the node's variable goes.
    Node tg xs -> do
      ys <- traverse (instantiate Nothing at b) xs
      pure Term {at, metadata = ms, node = Node tg ys}
    n -> do
      n' <- parts go n
      pure (normalise Term {at, metadata = ms, node = n'})
  where
    go = instantiate landing at b
    -- Each part, and the elements of each spread in place of it.
    spliced xs = concat <$> traverse element xs
    element x = case x.node of
      Spreading y -> elementsOf <$> go y
      _ -> (: []) <$> go x
    codeHole env c (i, h) = case h.site of
      SpreadSite e -> do
        x <- instantiate Nothing at b h.term
        let l = normalise x
        traverse_ (declared h.term) (declaredNames e (elementsOf l))
        l' <- landHole env c i h l {node = List (elementsOf l)}
        pure (Hole h.site l')
      _ -> Hole h.site <$> instantiate (holeLanding env c i h) at b h.term
    -- A constructor or field a spread declares can't be qualified.
    declared written i = case i.name of
      Qual {} ->
        failAt written $ \e ->
          ArgumentNotAName MkArgumentNotAName {expansion = e, name = i.name}
      _ -> pure ()
    -- A macro name that is a head variable becomes the name it is bound
    -- to, without metadata.
    macroOf i = case i.name of
      Unqual o
        | Just x <- Map.lookup (LexicalFastString (occNameFS o)) b -> case x.node of
            Ident j -> j
            _ -> pprPanic "Macrame.Internal.Expand.instantiate" (pprTerm x)
      _ -> i
    notAName env h = case h.term.node of
      Bound v
        | binderSite env h,
          Ident i <- (bound b v).node,
          Qual {} <- i.name ->
            failAt h.term $ \e ->
              ArgumentNotAName MkArgumentNotAName {expansion = e, name = i.name}
      _ -> pure ()

-- | The copies of a loop, in order. See Note [Expansion].
runLoop :: Maybe Landing -> SrcSpan -> Bindings -> Loop -> Expanding [Term]
runLoop landing at b0 l = go b0 l.qualifiers
  where
    go b qs = case qs of
      [] -> pure <$> instantiate landing at b l.repeated
      Generator p xs : rest -> do
        list <- instantiate Nothing at b xs
        concat <$> traverse (each b p rest) (elementsOf list)
      LetBindings ns : rest -> do
        c <- context
        b' <- named c.env.here at b ns
        go b' rest
    each b p rest x = case match b p x of
      Just b' -> go b' rest
      Nothing -> pprPanic "Macrame.Internal.Expand.runLoop" (pprPattern p <+> pprTerm x)

-- | The elements of an instantiated spread operand. The checker made
-- sure it is a list.
elementsOf :: Term -> [Term]
elementsOf x = case (normalise x).node of
  List ys -> ys
  _ -> pprPanic "Macrame.Internal.Expand.elementsOf" (pprTerm x)

-- | The names a spread of constructors or record fields declares: each
-- constructor, the fields of a record constructor, each field.
declaredNames :: Elements -> [Term] -> [Identifier]
declaredNames e ts = case e of
  ConstructorElements -> concatMap constructor ts
  FieldElements -> concatMap field ts
  _ -> []
  where
    constructor t = case t.node of
      Node tg (c : rest)
        | isRecCon tg -> nameIn c ++ concatMap fieldsOf rest
        | otherwise -> nameIn c
      _ -> []
    fieldsOf t = case t.node of
      List fs -> concatMap field fs
      _ -> []
    field t = case t.node of
      Annotated l _ -> nameIn l
      _ -> []
    nameIn t = case t.node of
      Ident i -> [i]
      _ -> []

-- | Whether a hole is where a name binds. See Note [Expansion].
binderSite :: ExpandEnv -> Hole -> Bool
binderSite env h = case h.site of
  PatternSite -> True
  NameSite | Just p <- sourcePlace h.term.at -> Set.member p env.binders
  _ -> False

-- | The term a head variable is bound to.
bound :: Bindings -> Bound -> Term
bound b v = case Map.lookup (LexicalFastString (occNameFS (rdrNameOcc name))) b of
  Just x -> x
  Nothing -> pprPanic "Macrame.Internal.Expand.bound" (text "unbound:" <+> ppr name)
  where
    name = unLoc v.name

-- | The parts of a node, each changed. Metadata is apart.
parts :: (Applicative f) => (Term -> f Term) -> Node -> f Node
parts f n = case n of
  -- Callers handle uses first.
  Use _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a use")
  -- Only bodies have spreads and loops, and 'instantiate' takes them
  -- first.
  Spreading _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a spread")
  Unchecked _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a loop")
  Loop _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a loop")
  Code c -> (\hs -> Code (withHoles hs c)) <$> traverse hole c.holes
  _ -> traverseParts f n
  where
    hole h = Hole h.site <$> f h.term

-- | A piece of metadata with each field changed.
onFields :: (Applicative f) => (Term -> f Term) -> Piece -> f Piece
onFields f p = Piece p.tag <$> traverse f p.fields

-- | The location a name of a body gets, from the module it is written
-- in, the root's location and its own. It is the root's, but a name
-- written in this module keeps its own offsets: see
-- Note [Captured names] in "Macrame.Internal.Capture".
nameAt :: ExpandEnv -> Module -> SrcSpan -> SrcSpan -> SrcSpan
nameAt env m at from = case at of
  RealSrcSpan r _ | m == env.here -> RealSrcSpan r (getBufSpan from)
  _ -> at

-- | The identifier, at another location.
identifierAt :: SrcSpan -> Identifier -> Identifier
identifierAt at i = identifierWith at i.meaning i
