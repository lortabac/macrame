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
    Limits (..),
    limitsOf,
    bindingSpans,

    -- * Expanding
    Rewritten (..),
    expandModule,

    -- * Internal

    -- | Exported for the unit tests.
    Outcome (..),
    Expanded (..),
    expandUse,
    normalise,
  )
where

import Control.Monad (ap, liftM, when)
import Data.Data (Data, gmapT)
import Data.Foldable (toList, traverse_)
import Data.List (partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Hs (GhcPs, LHsDecl, LHsExpr, LHsType)
import GHC.Parser.Annotation (LocatedN, getLocA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (OccName, isTcOcc, occNameFS)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), RealSrcSpan, SrcSpan (..), unLoc)
import GHC.Unit.Module (Module, moduleName)
import GHC.Utils.Outputable (SDoc, ppr, text, (<+>))
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Check (TypeResolution (..), typeVerdict)
import Macrame.Internal.Clause (snippet)
import Macrame.Internal.Description
  ( Constructors (..),
    Description (..),
    dataDescTerm,
    isRecCon,
  )
import Macrame.Internal.Diagnostic
  ( ArgumentNotAName (..),
    ClauseLine (..),
    Diagnostic (..),
    Expansion (..),
    Frame (..),
    Global,
    MacroCycle (..),
    MacroExpansionTooDeep (..),
    MacroExpansionTooLarge (..),
    NoMatchingMacroClause (..),
    NotLocalReason (..),
    NotLocalType (..),
    Reported (..),
    SizeLimit (..),
  )
import Macrame.Internal.Hygiene
  ( FreshCount (..),
    Renaming (..),
    TypeArguments,
    renameLocals,
  )
import Macrame.Internal.Match (Bindings, match, matchHead)
import Macrame.Internal.Names (NameBindings, NameFailure (..), buildNames)
import Macrame.Internal.Options (Options (..))
import Macrame.Internal.Pattern (Pattern)
import Macrame.Internal.Regroup (Origin (..), Sourced (..), regroupDecls)
import Macrame.Internal.Resolve (Resolved)
import Macrame.Internal.Scope (Entity (..), toGlobal)
import Macrame.Internal.Sort (Result (..))
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Term
  ( Bound (..),
    Elements (..),
    Hole (..),
    Identifier (..),
    Loop (..),
    Node (..),
    Piece (..),
    Qualifier (..),
    SiteKind (..),
    Sorted (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    erase,
    identical,
    noSyntaxInside,
    pprPattern,
    pprTerm,
    relocateCode,
    size,
    useWithArguments,
    useWithMacro,
    withHoles,
  )
import Macrame.Internal.Walk
  ( Event (..),
    ExprUse (..),
    NameRole (..),
    TypeUse (..),
    What (..),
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
3. The name bindings of the clause are built: see Note [Name bindings]
   in "Macrame.Internal.Names". The local binders of the body get
   fresh names, numbered on within the outermost use: see
   Note [Hygiene] in "Macrame.Internal.Hygiene". Then the body is
   instantiated: each head variable becomes the term it is bound to,
   as it is, and each placeholder the name built for it; each use in
   the body is expanded there, with the same rules; the rest of the
   body is copied.
4. The use's own metadata goes after the result's: metadata passes
   from one macro to the next. It is erased only when the whole
   outermost use is done.

Locations: the code a body gives carries the location of the root use,
and so does a built name. The terms a head variable is bound to keep
their own. So an error GHC finds in generated code points at the use,
and one in an argument points into the argument. A use nested in an
argument is its own root, so its code carries its own location.
Relocation is done while instantiating: afterwards the two can't be
told apart.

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
the elements in.

Loops: a loop becomes the list of its copies. Its qualifiers run left
to right, with the bindings so far: a generator's list is
instantiated, its metadata dropped, and the rest runs once per element,
with the pattern's variables bound to it; a let adds its placeholders,
built as the where part's are. When no qualifier is left, the repeated
term is instantiated: that is one copy. A loop in code is a hole whose
term becomes the copies: the writer puts them in place of the
placeholder. The checker made sure that every pattern matches.

Some uses can't be expanded: one of a macro whose clauses were not
read. Meeting one anywhere abandons the whole outermost use: it is left
as written, with no message, and GHC reports the expand it can't find.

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
    source :: Maybe String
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
    binders :: Set RealSrcSpan,
    limits :: Limits,
    -- | The local declarations descOf can read, by name.
    descriptions :: Map OccName Description,
    -- | Resolve the type named after descOf when the name arrives during
    -- expansion, in the segment where it is.
    typeName :: LocatedN RdrName -> TypeResolution,
    -- | Whether the module turns RequiredTypeArguments on: bodies are
    -- renamed for the module where they are compiled.
    typeArguments :: TypeArguments
  }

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
bindingSpans :: [Event] -> Set RealSrcSpan
bindingSpans events =
  Set.fromList
    [ r
    | Event {what = NameEvent role n} <- events,
      binds role,
      RealSrcSpan r _ <- [getLocA n]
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
    resolved :: [Resolved]
  }

-- | Expand the outermost uses given, and put the results in the
-- declarations. A use that can't be expanded is left alone. The uses
-- written in field types of the declarations descOf reads go first.
-- See Note [Expansion].
expandModule :: ExpandEnv -> [Sorted] -> [LHsDecl GhcPs] -> Rewritten
expandModule env uses ds =
  Rewritten
    { decls = rewrite replacements ds,
      diagnostics =
        [d | (_, Failed d) <- outcomes]
          -- Once per declaration, however many uses read it.
          ++ concatMap toList (Map.elems (Map.fromList undescribed)),
      resolved = concatMap (\(_, x) -> x.resolved) expanded
    }
  where
    fieldSpans =
      Set.fromList [r | Described cs <- Map.elems env.descriptions, r <- cs.fieldUses]
    inField s = case s.term.at of
      RealSrcSpan r _ -> Set.member r fieldSpans
      UnhelpfulSpan _ -> False
    (fields, others) = partition inField uses
    first = [(s, expandUse env Set.empty s.term) | s <- fields]
    failed =
      Set.fromList
        [ r
        | (s, Expanded {outcome = Failed _}) <- first,
          RealSrcSpan r _ <- [s.term.at]
        ]
    expanded = first ++ [(s, expandUse env failed s.term) | s <- others]
    outcomes = [(s, x.outcome) | (s, x) <- expanded]
    undescribed = [(o, d) | (_, BadDeclaration o d) <- outcomes]
    replacements =
      Map.fromList
        [ (r, replacement s (erase x))
        | (s, Done x) <- outcomes,
          RealSrcSpan r _ <- [s.term.at]
        ]

-- * Rewriting

-- | A use's result, as syntax.
data Replacement
  = -- | For a use in an expression.
    AsExpr (LHsExpr GhcPs)
  | -- | For a use in a type.
    AsTy (LHsType GhcPs)
  | -- | For a line.
    AsDecls [LHsDecl GhcPs]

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

-- | Put the results in place of the uses, by the use's location. Any
-- other use is left as written, with what is inside it. A line's
-- declarations are not rewritten again: they hold no use. Each list
-- of declarations is regrouped.
rewrite :: forall a. (Data a) => Map RealSrcSpan Replacement -> a -> a
rewrite rs x
  | Just Refl <- eqT @a @[LHsDecl GhcPs] = regroupDecls (concatMap decl x)
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = case exprUse x of
      Just u -> case lookupAt u.at of
        Just (AsExpr e) -> e
        _ -> x
      Nothing -> gmapT (rewrite rs) x
  | Just Refl <- eqT @a @(LHsType GhcPs) = case typeUse x of
      Just u -> case lookupAt u.at of
        Just (AsTy ty) -> ty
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
      _ -> [Sourced Written (rewrite rs d)]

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

-- | What a root use gives, and the type names it resolved.
data Expanded = Expanded {outcome :: Outcome, resolved :: [Resolved]}

-- | Expand a use, as a root. The set has the field uses that failed as
-- roots. See Note [Expansion].
expandUse :: ExpandEnv -> Set RealSrcSpan -> Term -> Expanded
expandUse env failed t = case t.node of
  Use u -> case u.macro.referent of
    -- Checked uses always have one.
    Nothing -> Expanded {outcome = Abandoned, resolved = []}
    Just e ->
      let fresh = Progress {expansions = 0, resolved = [], nextFresh = FreshCount 1}
          (r, p) = run (root t) (start (toGlobal e)) fresh
       in Expanded {outcome = outcomeOf r, resolved = reverse p.resolved}
  _ -> pprPanic "Macrame.Internal.Expand.expandUse" (pprTerm t)
  where
    outcomeOf r = case r of
      Right x -> Done x
      Left Unexpandable -> Abandoned
      Left (Stopped d) -> Failed d
      Left (Undescribed o ds) -> BadDeclaration o ds
    start g =
      Context
        { env,
          outermost = g,
          active = [],
          depth = 0,
          place = InModule,
          failedFields = failed
        }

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
    failedFields :: Set RealSrcSpan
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

-- | What one outermost use has done so far: the expansions it caused,
-- the type names it resolved, last first, and the number of the next
-- fresh name.
data Progress = Progress
  { expansions :: !Int,
    resolved :: [Resolved],
    nextFresh :: !FreshCount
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

-- | The bindings with the placeholders of a clause added. See
-- Note [Name bindings] in "Macrame.Internal.Names".
named :: Module -> SrcSpan -> Bindings -> NameBindings -> Expanding Bindings
named here at b ns = case buildNames here at b ns of
  Right b' -> pure b'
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

-- | Count one expansion, and stop if there are too many. The record is
-- built in full: @expansions@ is also a field of 'Limits'.
countExpansion :: Term -> Expanding ()
countExpansion t = do
  c <- context
  n <- Expanding (\_ k -> (Right (k.expansions + 1), k))
  let l = c.env.limits.expansions
  if n > l
    then tooLarge t (TooManyExpansions l)
    else Expanding $ \_ k ->
      ( Right (),
        Progress {expansions = n, resolved = k.resolved, nextFresh = k.nextFresh}
      )

-- | Keep a type name resolved during expansion. Built in full, as in
-- 'countExpansion'.
recordType :: Resolved -> Expanding ()
recordType r = Expanding $ \_ k ->
  ( Right (),
    Progress
      { expansions = k.expansions,
        resolved = r : k.resolved,
        nextFresh = k.nextFresh
      }
  )

-- | A body with its local binders renamed, numbered on from the last
-- fresh name.
renamed :: Term -> Expanding Term
renamed t = Expanding $ \c k ->
  let r = renameLocals c.env.typeArguments k.nextFresh t
   in (Right r.term, k {nextFresh = r.next})

-- | Stop if a term of this size is too big.
checkNodes :: Term -> Int -> Expanding ()
checkNodes t n = do
  c <- context
  let l = c.env.limits.nodes
  when (n > l) (tooLarge t (TooManyNodes l))

-- | A use, as a root: its arguments first, then the use.
root :: Term -> Expanding Term
root t = case t.node of
  Use u -> do
    ms <- traverse (onFields argument) t.metadata
    args <- traverse argument u.arguments
    apply atRoot t.at t {metadata = ms} (useWithArguments args u)
  _ -> argument t

-- | A term in an argument: each use in it is a root.
argument :: Term -> Expanding Term
argument t = case t.node of
  Use _ -> root t
  _ -> do
    ms <- traverse (onFields argument) t.metadata
    n <- parts argument t.node
    pure (normalise t {metadata = ms, node = n})

-- | Expand a use whose arguments are done: check it, pick a clause and
-- instantiate its body, or read the declaration for descOf. The code
-- gets the location given. See Note [Expansion].
apply ::
  Enter ->
  SrcSpan ->
  Term ->
  Use ->
  Expanding Term
apply enter at t u = do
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
              b' <- named c.env.here at b cl.names
              body <- renamed cl.body
              instantiate at b' body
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
              inModule (dataDescTerm i.at a <$> instantiate i.at Map.empty cs.term)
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
-- code at the location given. See Note [Expansion].
instantiate :: SrcSpan -> Bindings -> Term -> Expanding Term
instantiate at b t = do
  ms <- traverse (onFields go) t.metadata
  case t.node of
    -- The bound term as it is, with the variable's metadata after its
    -- own.
    Bound v -> do
      let x = bound b v
      pure x {metadata = x.metadata ++ ms}
    Use u -> do
      args <- traverse go u.arguments
      let u' = useWithArguments args (useWithMacro (macroOf u.macro) u)
      apply nested at t {metadata = ms} u'
    Loop l -> do
      copies <- runLoop at b l
      pure Term {at, metadata = ms, node = List copies}
    Unchecked _ -> pprPanic "Macrame.Internal.Expand.instantiate" (pprTerm t)
    Code c -> do
      env <- (.env) <$> context
      traverse_ (notAName env) c.holes
      hs <- traverse codeHole c.holes
      pure
        Term
          { at,
            metadata = ms,
            node = Code (relocateCode at (withHoles hs c))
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
    n -> do
      n' <- parts go n
      pure (normalise Term {at, metadata = ms, node = moved n'})
  where
    go = instantiate at b
    -- Each part, and the elements of each spread in place of it.
    spliced xs = concat <$> traverse element xs
    element x = case x.node of
      Spreading y -> elementsOf <$> go y
      _ -> (: []) <$> go x
    codeHole h = case h.site of
      SpreadSite e -> do
        x <- go h.term
        let l = normalise x
        traverse_ (declared h.term) (declaredNames e (elementsOf l))
        pure (Hole h.site l {node = List (elementsOf l)})
      _ -> Hole h.site <$> go h.term
    -- A constructor or field a spread declares can't be qualified.
    declared written i = case i.name of
      Qual {} ->
        failAt written $ \e ->
          ArgumentNotAName MkArgumentNotAName {expansion = e, name = i.name}
      _ -> pure ()
    moved n = case n of
      Ident i -> Ident (identifierAt at i)
      _ -> n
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
runLoop :: SrcSpan -> Bindings -> Loop -> Expanding [Term]
runLoop at b0 l = go b0 l.qualifiers
  where
    go b qs = case qs of
      [] -> pure <$> instantiate at b l.repeated
      Generator p xs : rest -> do
        list <- instantiate at b xs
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
  NameSite | RealSrcSpan r _ <- h.term.at -> Set.member r env.binders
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
  Ident _ -> pure n
  Lit _ -> pure n
  List xs -> List <$> traverse f xs
  Tuple a b cs -> Tuple <$> f a <*> f b <*> traverse f cs
  Unit -> pure n
  Annotated e ty -> Annotated <$> f e <*> f ty
  App g xs -> App <$> f g <*> traverse f xs
  TypeForm x -> TypeForm <$> f x
  -- Callers handle uses first.
  Use _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a use")
  -- Only bodies have spreads and loops, and 'instantiate' takes them
  -- first.
  Spreading _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a spread")
  Unchecked _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a loop")
  Loop _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a loop")
  Bound _ -> pure n
  ConsChain xs tl -> ConsChain <$> traverse f xs <*> f tl
  Node tg xs -> Node tg <$> traverse f xs
  Code c -> (\hs -> Code (withHoles hs c)) <$> traverse hole c.holes
  where
    hole h = Hole h.site <$> f h.term

-- | A piece of metadata with each field changed.
onFields :: (Applicative f) => (Term -> f Term) -> Piece -> f Piece
onFields f p = Piece p.tag <$> traverse f p.fields

-- | The identifier, at another location. Built in full: @at@ is also a
-- field of 'Term', so a record update would be ambiguous.
identifierAt :: SrcSpan -> Identifier -> Identifier
identifierAt at i =
  Identifier {name = i.name, at, writtenIn = i.writtenIn, referent = i.referent}
