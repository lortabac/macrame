{-# LANGUAGE MonoLocalBinds #-}

-- | Hygiene of local binders: the local binders of a body get fresh
-- names before expansion. Pure.
--
-- See Note [Hygiene].
module Macrame.Internal.Hygiene
  ( -- * Options
    TypeArguments (..),
    typeArgumentsOf,

    -- * Renaming
    FreshCount (..),
    Renaming (..),
    renameLocals,

    -- * Scoping
    Scoping (..),
    BinderId,
    Binder (..),
    NewName (..),
    Occurrence (..),
    Role (..),
    Visibility (..),
    scopingOf,
    locallyBound,
    unusedLocals,

    -- * Spreads in patterns
    PatternSpread (..),
    ListOrigin (..),
    spreadClashes,

    -- * Reads of fresh lists
    ListRead (..),
    ReadVerdict (..),
    strayReads,

    -- * Fresh names
    freshName,
    isFreshName,

    -- * Record fields
    isFieldBind,
    fieldLabel,
    punned,
    punName,
    unpun,

    -- * Opaque forms
    opaqueExpr,

    -- * Scoping ordinary code (used by later checks)

    -- | Code with no holes: nothing is renamed.
    Env,
    emptyEnv,
    scopeSyntax,
  )
where

import Control.Monad (ap, foldM, guard, liftM, when)
import Data.Char (isDigit)
import Data.Data (Data, gmapM, gmapQ, gmapQi, gmapT)
import Data.Foldable (toList, traverse_)
import Data.Function (on)
import Data.List (find, inits, nubBy, sortBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Traversable (mapAccumM)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT, typeOf, typeRep, typeRepTyCon)
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Driver.DynFlags (DynFlags, xopt)
import GHC.Hs
  ( ExprLStmt,
    FieldOcc,
    GRHS (..),
    GRHSs (..),
    GhcPs,
    HsBindLR (..),
    HsDecl (..),
    HsDoFlavour (..),
    HsExpr (..),
    HsFieldBind,
    HsLocalBinds,
    HsLocalBindsLR (..),
    HsQuote (..),
    HsRecFields (..),
    HsType (..),
    HsUntypedSplice (..),
    HsValBindsLR (..),
    LGRHS,
    LHsBind,
    LHsDecl,
    LHsExpr,
    LHsType,
    LMatch,
    LPat,
    Match (..),
    ParStmtBlock,
    Pat (..),
    PatSynBind (..),
    RuleBndr (..),
    RuleDecl,
    Sig,
    SpliceDecl (..),
    SpliceDecoration (..),
    StmtLR (..),
  )
import GHC.LanguageExtensions qualified as LangExt
import GHC.Parser.Annotation (LocatedN, getLocA, noAnn, noAnnSrcSpan)
import GHC.Types.Name.Occurrence
  ( OccName,
    isTvOcc,
    isVarOcc,
    mkOccNameFS,
    occNameFS,
    occNameSpace,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    getLoc,
    leftmost_smallest,
    unLoc,
  )
import GHC.Utils.Monad.State.Strict (State, evalState, get, gets, modify, put, runState)
import GHC.Utils.Outputable (text)
import GHC.Utils.Panic (pprPanic)
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Compat
  ( SpecialiseParts (..),
    bindsList,
    matchPats,
    specialiseParts,
    withMatchPats,
  )
import Macrame.Internal.Diagnostic
  ( Diagnostic (..),
    LocalBinder (..),
    UnusedMacroLocal (MkUnusedMacroLocal),
  )
import Macrame.Internal.Diagnostic qualified as Diagnostic
import Macrame.Internal.NameBinding
  ( BindingValue (..),
    NameBinding (..),
    NameBindings,
    nameBindings,
  )
import Macrame.Internal.Regroup (isApart)
import Macrame.Internal.Sort (freshListSort, freshNameSort)
import Macrame.Internal.Term
  ( Bound (MkBound),
    Code,
    Elements (..),
    Hole (..),
    Identifier (..),
    Loop (..),
    LoopSyntax (..),
    Node (..),
    Piece (..),
    Qualifier (..),
    RepeatedSyntax (..),
    SiteKind (..),
    Syntax (..),
    Term (..),
    Use (..),
    code,
    noSyntaxInside,
    placeholderIndex,
    useWithArguments,
    withHoles,
  )
import Macrame.Internal.Term qualified as Term
import Macrame.Internal.Walk (bareWord, patSpread)

{- Note [Hygiene]

A local binder of a body is a variable the body binds inside an
expression or a function: a lambda or function parameter, a case or do
variable, a name of a let or where group. Before the body is filled
in, each one gets a fresh name, _name%n, and so do the names that
refer to it. So the body can't capture a name the user passed.

One walk does it all:

- it goes over the body's terms, over GHC's tree in opaque code, and
  into a hole's term at its placeholder, with the scope of that place;
- binders follow Haskell's rules: patterns left to right, let and
  where groups recursive, do statements in order, mdo and rec all at
  once;
- it renames, and records each binder and each variable it meets
  (Scoping): for the unused binder warning, and for the check that a
  local binder is passed only as an Expr;
- a placeholder is entered once. Holes it never reached (under a
  pattern synonym, inside an opaque form) are walked at the end, with
  an empty scope.

A pattern synonym declaration gets one more walk, which renames
nothing: see Note [Pattern synonyms].

Not binders: head variables, placeholders and loop variables (they are
holes); the top-level definitions of a declaration body, methods,
fields, constructors, type variables. Nothing at the top of a
declaration body goes in the scope, so lookups leave those names
alone. A let or where group has one binder per spelling: an equation
loop's function comes from the loop's code.

Numbers are unique within one outermost use (Note [Expansion] in
"Macrame.Internal.Expand"), so two expansions of one body are never
identical.

The read body still has raw loops. scopingOf walks them too: their
loop variables and let placeholders hide outer binders. Renaming runs
only on checked bodies, which have no raw loops.

In a raw loop, a Spread in a pattern has no hole yet. Its operand is
walked as a use of a name, or it would be a binder.

The operand of a Spread in a pattern is a hole, and its placeholder is
no binder. The walk also records these Spreads, with the binding that
makes each list, since a list can be the operand of only one Spread
(spreadClashes). A Spread in a loop counts once, for all the copies.

A Spread puts its list in scope like the variables of its pattern. A
generator over a fresh list and a spread of one are reads. In a checked
body a fresh list is one of these or the operand of a Spread, with one
exception: the arguments of a use of a macro whose signature the plugin
rejects are not sort-checked, so a fresh list can stand anywhere there.
It counts as a read too. The walk records whether the list is in scope
at each read (strayReads).

A loop's qualifiers are walked where the loop stands, so they don't see
the patterns it repeats. In a let or where group, a rec block and mdo, a
view pattern sees only the lists from outside the group and from the
Spreads to its left: GHC lets it use no other variable of the group. The
holes walked at the end are inside a form the walk skips: a read there,
or a loop variable that holds a fresh name, is an error.

See Note [What is not renamed].
-}

{- Note [What is not renamed]

These binders keep their name, and so do the names that refer to them:

- binders in scope where an opaque form is written: a record wildcard
  (T {..}), proc, a quasi-quote, or a splice other than a line
  placeholder of a [d| |] body. GHC resolves names there that the
  plugin can't see (the wildcard's fields, the arrow operands that
  escape proc, a quoter's text, a splice's result), so we leave them.
  Nothing inside proc, a quasi-quote or a splice is walked; the
  explicit fields of a wildcard are;
- with RequiredTypeArguments on, a binder whose scope has a type
  variable of its spelling: it may be used as a type. Without the
  extension a type variable can't be a term binder.

Facts says what a scope holds. It is worked out once per walk, bottom
up, for each expression, match, statement, binding, guarded right side
and pattern.

A kept binder still shadows outer ones. It is never reported unused:
it may have uses the walk can't see. Names after a wildcard, splice or
quasi-quote pattern are marked PossiblyBound.
-}

{- Note [Pattern synonyms]

The walk skips pattern synonym declarations, so the variables bound in
one keep their names. But a name that refers to one of them must not be
looked up as a name of the module: see
Note [Names resolved where they are written] in
"Macrame.Internal.References". So each declaration is also walked on its
own, by the same scoping rules, to know which names are local and which
forms are opaque. This second walk renames nothing.

What it finds is kept apart (patternSynonyms). For everything else the
declaration stays skipped: a fresh list can't be read there, its
variables are never reported unused, and they can be passed as a Var.

The second walk enters the holes of the declaration where they stand, so
it knows which names in an argument are local. The main walk still
enters them last, with an empty scope, and renames their binders.
-}

-- Results

-- | The number of the next fresh name.
newtype FreshCount = FreshCount Int

-- | Whether RequiredTypeArguments is on where the code is compiled.
-- See Note [What is not renamed].
data TypeArguments = RequiredTypeArguments | NoRequiredTypeArguments

-- | Whether the flags turn RequiredTypeArguments on.
typeArgumentsOf :: DynFlags -> TypeArguments
typeArgumentsOf d
  | xopt LangExt.RequiredTypeArguments d = RequiredTypeArguments
  | otherwise = NoRequiredTypeArguments

-- | A body with its local binders renamed, the next number, and its
-- scoping.
data Renaming = Renaming {term :: Term, next :: FreshCount, scoping :: Scoping}

-- | The binders of a body and the names it uses. No binder or
-- occurrence inside an opaque form is recorded.
data Scoping = Scoping
  { binders :: [Binder],
    occurrences :: [Occurrence],
    -- | Where the opaque forms are.
    opaqueForms :: [SrcSpan],
    -- | One for each pattern synonym declaration, which the walk skips.
    -- See Note [Pattern synonyms].
    patternSynonyms :: [Scoping],
    -- | In the order the walk met them, which is not source order.
    patternSpreads :: [PatternSpread],
    -- | In the order the walk met them.
    listReads :: [ListRead],
    -- | Loop variables that hold a fresh name, inside a form the walk
    -- skips. Not those whose generator is there too.
    skippedFreshNames :: [LocatedN RdrName],
    -- | Whether the body holds a raw loop.
    hasRawLoop :: Bool
  }

-- | A @Spread@ in a pattern, as written: one for all the copies of a
-- loop.
data PatternSpread = PatternSpread
  { -- | The operand, a fresh list.
    list :: LocatedN RdrName,
    origin :: ListOrigin,
    -- | The loops that repeat it, innermost first.
    repeatedBy :: [SrcSpan]
  }

-- | A read of a fresh list. See 'listRead'.
data ListRead = ListRead
  { -- | At the read.
    list :: LocatedN RdrName,
    origin :: ListOrigin,
    verdict :: ReadVerdict,
    -- | The loops it is in a qualifier of, innermost first.
    qualifierOf :: [SrcSpan]
  }

-- | What the walk knows about a read where it is.
data ReadVerdict
  = -- | The list is in scope.
    Reaches
  | -- | It is not.
    NoPatternAround
  | -- | The read is inside a form the walk skips.
    InSkippedForm
  deriving (Eq, Show)

-- | Which binding makes a fresh list. Two lists can have one spelling:
-- the lets of two loops side by side.
data ListOrigin
  = -- | A binding of the where part.
    InWherePart
  | -- | Where the placeholder is bound.
    InLoopLet SrcSpan
  deriving (Eq)

-- | A binder, unique within one walk.
newtype BinderId = BinderId Int
  deriving (Eq, Ord, Show)

-- | A local binder. One per spelling in a let or where group, however
-- many equations it has.
data Binder = Binder
  { -- | Its first site.
    written :: LocatedN RdrName,
    ident :: BinderId,
    newName :: NewName,
    kind :: LocalBinder,
    -- | How many names refer to it as uses. Sites and signatures don't
    -- count.
    uses :: Int
  }

-- | What a binder is called in the result.
data NewName
  = Renamed RdrName
  | -- | See Note [What is not renamed].
    Kept

-- | An unqualified variable of a body.
data Occurrence = Occurrence
  { -- | As written.
    written :: LocatedN RdrName,
    role :: Role,
    -- | The local binder it refers to, if any.
    binder :: Maybe BinderId,
    visibility :: Visibility
  }

-- | What an occurrence is.
data Role
  = PlainUse
  | -- | A pun in a construction or an update. Its span is the field
    -- label's.
    PunUse
  | BindingSite
  | -- | A pun in a pattern.
    PunBindingSite
  | -- | In a signature or a pragma.
    InSignature
  deriving (Eq, Show)

-- | Whether a name may be bound by something the walk can't see.
data Visibility
  = Visible
  | -- | After a record wildcard, splice or quasi-quote pattern.
    PossiblyBound
  deriving (Eq, Show)

-- | The body with its local binders renamed, numbered from the count
-- given, with the flags of the module where it is compiled. The body
-- must be checked: it can't hold raw loops.
renameLocals :: TypeArguments -> FreshCount -> Term -> Renaming
renameLocals ta n t =
  let (t', s) = runState (term emptyEnv t) (start Rename ta n (gatherBody t))
   in Renaming {term = t', next = FreshCount s.counter, scoping = scopingFrom s}

-- | The scoping of a body, read or checked. Nothing is renamed.
scopingOf :: TypeArguments -> Term -> Scoping
scopingOf ta t = scopingFrom (snd (runState (term emptyEnv t) st))
  where
    st = start ScopeOnly ta (FreshCount 1) (gatherBody t)

-- | The scoping of ordinary code, from a scope. It has no holes.
scopeSyntax :: (Data a) => TypeArguments -> Env -> a -> Scoping
scopeSyntax ta env x = scopingFrom (snd (runState (syntax env x) st))
  where
    st = start ScopeOnly ta (FreshCount 1) (snd (runState (gather Map.empty x) Map.empty))

-- | Spans of the names that belong to a local binder, any role.
locallyBound :: Scoping -> Set RealSrcSpan
locallyBound s =
  Set.fromList
    [r | o <- s.occurrences, isJust o.binder, RealSrcSpan r _ <- [getLocA o.written]]

-- | The local binders of a macro's body that the body never uses. Not
-- those whose name starts with @_@, nor kept ones.
unusedLocals :: TypeArguments -> RdrName -> Term -> [Diagnostic]
unusedLocals ta macro t =
  [ UnusedMacroLocal
      MkUnusedMacroLocal
        { Diagnostic.at = getLocA b.written,
          Diagnostic.name = unLoc b.written,
          Diagnostic.macro = macro,
          Diagnostic.binder = b.kind
        }
  | b <- (scopingOf ta t).binders,
    b.uses == 0,
    Renamed _ <- [b.newName],
    take 1 (occNameString (rdrNameOcc (unLoc b.written))) /= "_"
  ]

-- | An error at each @Spread@ of a fresh list but the leftmost one, in
-- source order.
spreadClashes :: Scoping -> [Diagnostic]
spreadClashes sc =
  [ scopeError s.list (Diagnostic.SpreadTwice (getLocA first.list))
  | (s, before) <- zip sorted (inits sorted),
    Just first <- [find (sameList s) before]
  ]
  where
    sorted = byPlace (.list) sc.patternSpreads
    sameList a b = listKey a.list a.origin == listKey b.list b.origin

-- | The errors of the reads of fresh lists, and of the loop variables
-- that hold a fresh name, in source order. A list that no Spread binds
-- gets one, at its leftmost read. None if the body holds a raw loop: a
-- Spread in it was not seen.
strayReads :: Scoping -> [Diagnostic]
strayReads sc
  | sc.hasRawLoop = []
  | otherwise = map (uncurry scopeError) (byPlace fst (strays ++ locals))
  where
    sorted = byPlace (.list) sc.listReads
    spreads = byPlace (.list) sc.patternSpreads
    locals = [(n, Diagnostic.LocalInSkippedForm) | n <- sc.skippedFreshNames]
    strays =
      [ (r.list, p)
      | (r, before) <- zip sorted (inits sorted),
        Just p <- [problem r before]
      ]
    problem :: ListRead -> [ListRead] -> Maybe Diagnostic.ScopeProblem
    problem r before = case r.verdict of
      Reaches -> Nothing
      InSkippedForm -> Just Diagnostic.ReadInSkippedForm
      NoPatternAround -> case filter (binds r) spreads of
        []
          | any (sameRead r) before -> Nothing
          | otherwise -> Just Diagnostic.NoSpread
        ss@(s : _) -> Just $ case find (repeats r) ss of
          Just o -> Diagnostic.ReadInOwnQualifier (getLocA o.list)
          Nothing -> Diagnostic.ReadOutsideScope (getLocA s.list)
    binds :: ListRead -> PatternSpread -> Bool
    binds r s = listKey r.list r.origin == listKey s.list s.origin
    repeats :: ListRead -> PatternSpread -> Bool
    repeats r s = any (`elem` s.repeatedBy) r.qualifierOf
    sameRead :: ListRead -> ListRead -> Bool
    sameRead a b =
      b.verdict == NoPatternAround
        && listKey a.list a.origin == listKey b.list b.origin

-- | What tells fresh lists apart: the spelling and the binding that makes
-- it. Not the name: one written in a type is in another namespace.
listKey :: LocatedN RdrName -> ListOrigin -> (LexicalFastString, ListOrigin)
listKey n o = (nameSpelling n, o)

-- | An error at a fresh list, or at a loop variable.
scopeError :: LocatedN RdrName -> Diagnostic.ScopeProblem -> Diagnostic
scopeError n p =
  FreshNameScope
    Diagnostic.MkFreshNameScope
      { Diagnostic.at = getLocA n,
        Diagnostic.name = unLoc n,
        Diagnostic.problem = p
      }

-- | In source order, by the place of a name.
byPlace :: (a -> LocatedN RdrName) -> [a] -> [a]
byPlace name = sortBy (leftmost_smallest `on` (getLocA . name))

-- | @_name%n@, in the namespace of the name.
freshName :: FreshCount -> RdrName -> RdrName
freshName (FreshCount n) r = case r of
  Unqual o ->
    Unqual (mkOccNameFS (occNameSpace o) (fsLit spelled))
    where
      spelled = "_" ++ occNameString o ++ "%" ++ show n
  _ -> r

-- | Whether a name was made by 'freshName': @_@, a name, @%@, digits.
isFreshName :: RdrName -> Bool
isFreshName r = case r of
  Unqual o
    | '_' : rest <- occNameString o,
      (_ : _, '%' : _ : _) <- span isDigit (reverse rest) ->
        True
  _ -> False

-- Scope

-- | What is in scope where the walk is.
data Env = Env
  { scope :: Map LexicalFastString Entry,
    -- | The visibility of the names met here.
    visibility :: Visibility,
    -- | The role of a name met as it is, outside an expression or a
    -- pattern.
    nameRole :: Role,
    lists :: Lists
  }

-- | What the walk knows about fresh lists where it is.
data Lists = Lists
  { -- | The lists of the lets of the loops around, and where they are
    -- bound.
    made :: Map LexicalFastString SrcSpan,
    -- | The lists a Spread binds in a pattern whose scope this is.
    bound :: Set LexicalFastString,
    -- | What a view pattern of the group around sees: the lists in
    -- scope where the group starts, and those of the Spreads to its
    -- left in its own pattern.
    beforeGroup :: Set LexicalFastString,
    reach :: Reach,
    -- | Loop variables whose generator has its error already.
    reported :: Set LexicalFastString,
    -- | The loops whose repeated code this is, innermost first.
    inRepeated :: [SrcSpan],
    -- | The loops whose qualifiers this is in, innermost first.
    inQualifiers :: [SrcSpan]
  }

-- | Whether the walk reached this place through the tree, or at the
-- end, inside a form it skips.
data Reach = Seen | Skipped

-- | No lists.
noLists :: Lists
noLists =
  Lists
    { made = Map.empty,
      bound = Set.empty,
      beforeGroup = Set.empty,
      reach = Seen,
      reported = Set.empty,
      inRepeated = [],
      inQualifiers = []
    }

-- | The same scope, after something that may bind names unseen.
possiblyBound :: Env -> Env
possiblyBound env =
  Env
    { scope = env.scope,
      visibility = PossiblyBound,
      nameRole = env.nameRole,
      lists = env.lists
    }

-- | The same scope, for names of another role.
withRole :: Role -> Env -> Env
withRole r env =
  Env
    { scope = env.scope,
      visibility = env.visibility,
      nameRole = r,
      lists = env.lists
    }

-- | A spelling in scope.
data Entry
  = Local BinderId NewName
  | -- | A loop variable or a placeholder of a loop's let, in raw loop
    -- syntax: it hides outer binders and is nothing itself.
    Hidden

-- | Nothing in scope.
emptyEnv :: Env
emptyEnv =
  Env
    { scope = Map.empty,
      visibility = Visible,
      nameRole = PlainUse,
      lists = noLists
    }

-- | Whether the walk renames, or only records.
data Mode
  = -- | Rename and record: a checked body, at expansion.
    Rename
  | -- | Only record: any body, or ordinary code.
    ScopeOnly

-- | The walk's state.
data St = St
  { mode :: Mode,
    typeArguments :: TypeArguments,
    -- | The number of the next fresh name.
    counter :: !Int,
    -- | The id of the next binder.
    nextBinder :: !Int,
    foundBinders :: Map BinderId Binder,
    -- | Last first.
    foundOccurrences :: [Occurrence],
    -- | Last first.
    foundOpaque :: [SrcSpan],
    -- | Last first.
    foundSynonyms :: [Scoping],
    -- | The holes of the code being walked.
    holes :: Map Int Term,
    -- | Holes entered already.
    visited :: Set Int,
    -- | Holes whose term changed.
    edited :: Set Int,
    -- | Whether the tree being walked changed.
    changed :: Bool,
    -- | The facts of the kept nodes. See 'gatherBody'.
    facts :: Map Key Facts,
    -- | The holes, of the code being walked, that are the operand of a
    -- @Spread@ in a pattern.
    spreadHoles :: Set Int,
    -- | Last first.
    foundSpreads :: [PatternSpread],
    -- | Last first.
    foundReads :: [ListRead],
    -- | Last first.
    foundSkippedFreshNames :: [LocatedN RdrName],
    sawRawLoop :: Bool
  }

-- | The walk.
type M = State St

-- | The state at the start of a walk.
start :: Mode -> TypeArguments -> FreshCount -> Map Key Facts -> St
start m ta (FreshCount n) fs =
  St
    { mode = m,
      typeArguments = ta,
      counter = n,
      nextBinder = 0,
      foundBinders = Map.empty,
      foundOccurrences = [],
      foundOpaque = [],
      foundSynonyms = [],
      holes = Map.empty,
      visited = Set.empty,
      edited = Set.empty,
      changed = False,
      facts = fs,
      spreadHoles = Set.empty,
      foundSpreads = [],
      foundReads = [],
      foundSkippedFreshNames = [],
      sawRawLoop = False
    }

-- | What a walk recorded.
scopingFrom :: St -> Scoping
scopingFrom s =
  Scoping
    { binders = Map.elems s.foundBinders,
      occurrences = reverse s.foundOccurrences,
      opaqueForms = reverse s.foundOpaque,
      patternSynonyms = reverse s.foundSynonyms,
      patternSpreads = reverse s.foundSpreads,
      listReads = reverse s.foundReads,
      skippedFreshNames = reverse s.foundSkippedFreshNames,
      hasRawLoop = s.sawRawLoop
    }

-- | How a name is spelled, as a key of the scope.
spellingOf :: OccName -> LexicalFastString
spellingOf o = LexicalFastString (occNameFS o)

-- | A new binder in scope, renamed unless its scope says otherwise (see
-- Note [What is not renamed]). The operand of a Spread puts its fresh
-- list in scope. Another placeholder, a hidden spelling or a name that is
-- not a variable binds nothing.
introduce :: LocalBinder -> Facts -> Env -> LocatedN RdrName -> M Env
introduce k fs env n = do
  s <- get
  case unLoc n of
    r | Just l <- spreadList s r -> pure (bindList l env)
    r@(Unqual o)
      | isVarOcc o,
        isNothing (placeholderIndex r),
        not (hidden env o) -> do
          let sp = spellingOf o
              b = BinderId s.nextBinder
              asType = case s.typeArguments of
                RequiredTypeArguments -> Set.member sp fs.typeVariables
                NoRequiredTypeArguments -> False
              kept = fs.hasOpaque || asType
              f = if kept then Kept else Renamed (freshName (FreshCount s.counter) r)
              new = Binder {written = n, ident = b, newName = f, kind = k, uses = 0}
          put
            s
              { nextBinder = s.nextBinder + 1,
                counter = if kept then s.counter else s.counter + 1,
                foundBinders = Map.insert b new s.foundBinders
              }
          pure env {scope = Map.insert sp (Local b f) env.scope}
    _ -> pure env

-- | The fresh list of a placeholder, if it is the operand of a Spread
-- in a pattern of the code being walked.
spreadList :: St -> RdrName -> Maybe LexicalFastString
spreadList s r = do
  i <- placeholderIndex r
  guard (Set.member i s.spreadHoles)
  t <- Map.lookup i s.holes
  case t.node of
    Bound (MkBound l _) -> Just (nameSpelling l)
    _ -> Nothing

-- | The scope with one more fresh list.
bindList :: LexicalFastString -> Env -> Env
bindList l env = env {lists = env.lists {bound = Set.insert l env.lists.bound}}

-- | The scope after a Spread, for the view patterns of a group.
passedList :: LexicalFastString -> Env -> Env
passedList l env =
  env {lists = env.lists {beforeGroup = Set.insert l env.lists.beforeGroup}}

-- | The scope at the start of a group: its view patterns see what is
-- in scope here.
groupStart :: Env -> Env
groupStart env = env {lists = env.lists {beforeGroup = env.lists.bound}}

-- | The scope of a view pattern's expression. In a group, only the
-- lists from outside it and from the Spreads to the left.
viewScope :: PatMode -> Env -> Env
viewScope m env = case m of
  Introduce _ _ -> env
  LookupOnly -> env {lists = env.lists {bound = env.lists.beforeGroup}}

-- | Whether a spelling is hidden by a raw loop.
hidden :: Env -> OccName -> Bool
hidden env o = case Map.lookup (spellingOf o) env.scope of
  Just Hidden -> True
  _ -> False

-- | Several binders, one per spelling: the first site wins.
introduceAll :: Facts -> Env -> [(LocatedN RdrName, LocalBinder)] -> M Env
introduceAll fs env ns =
  foldM (\e (n, k) -> introduce k fs e n) env (nubBy same ns)
  where
    same (a, _) (b, _) = rdrNameOcc (unLoc a) == rdrNameOcc (unLoc b)

-- | Hide some spellings. See 'Hidden'.
hide :: [LocatedN RdrName] -> Env -> Env
hide ns env = env {scope = foldr (\o -> Map.insert (spellingOf o) Hidden) env.scope occs}
  where
    occs = [o | L _ (Unqual o) <- ns]

-- | A name met in the tree: a placeholder is entered, a variable is
-- looked up, recorded and renamed.
occur :: Env -> Role -> LocatedN RdrName -> M (LocatedN RdrName)
occur env role n@(L l r) = case r of
  _ | Just i <- placeholderIndex r -> n <$ enter env i
  Unqual o | isVarOcc o -> case Map.lookup (spellingOf o) env.scope of
    Just Hidden -> pure n
    Just (Local b f) -> do
      record n role (Just b) env
      case f of
        Renamed r' -> L l r' <$ modify (\s -> s {changed = True})
        Kept -> pure n
    Nothing -> n <$ record n role Nothing env
  _ -> pure n

-- | Record an occurrence, and count it as a use of its binder.
record :: LocatedN RdrName -> Role -> Maybe BinderId -> Env -> M ()
record n role b env = modify $ \s ->
  s
    { foundOccurrences = o : s.foundOccurrences,
      foundBinders = case b of
        Just i | role == PlainUse || role == PunUse -> Map.adjust used i s.foundBinders
        _ -> s.foundBinders
    }
  where
    o = Occurrence {written = n, role, binder = b, visibility = env.visibility}
    used x = x {uses = x.uses + 1}

-- | An opaque form: its place is recorded.
opaqueAt :: SrcSpan -> M ()
opaqueAt at = modify (\s -> s {foundOpaque = at : s.foundOpaque})

-- Terms

-- | A term, with the scope where it stands.
term :: Env -> Term -> M Term
term env t = do
  ms <- traverse (piece env) t.metadata
  n <- case t.node of
    Ident i -> case i.name of
      Unqual o | isVarOcc o -> do
        L _ r <- occur env PlainUse (L (noAnnSrcSpan i.at) i.name)
        pure (Ident i {name = r})
      _ -> pure t.node
    Lit _ -> pure t.node
    Unit -> pure t.node
    Bound (MkBound n s) -> do
      when (s == freshListSort) (listRead env n)
      case env.lists.reach of
        Skipped
          | s == freshNameSort,
            not (Set.member (nameSpelling n) env.lists.reported) ->
              modify (\x -> x {foundSkippedFreshNames = n : x.foundSkippedFreshNames})
        _ -> pure ()
      pure t.node
    List xs -> List <$> traverse (term env) xs
    Tuple a b cs -> Tuple <$> term env a <*> term env b <*> traverse (term env) cs
    Annotated e ty -> Annotated <$> term env e <*> term env ty
    App f xs -> App <$> term env f <*> traverse (term env) xs
    TypeForm x -> TypeForm <$> term env x
    -- The macro is never a local binder: the checker resolves it.
    Use u -> (\as -> Use (useWithArguments as u)) <$> traverse (term env) u.arguments
    ConsChain xs tl -> ConsChain <$> traverse (term env) xs <*> term env tl
    Node tg xs -> Node tg <$> traverse (term env) xs
    Spreading x -> Spreading <$> term env x
    Unchecked l -> do
      m <- gets (.mode)
      case m of
        Rename -> pprPanic "Macrame.Internal.Hygiene.term" (text "a raw loop")
        ScopeOnly -> do
          modify (\s -> s {sawRawLoop = True})
          t.node <$ unchecked env l
    Loop l -> Loop <$> loop env l
    Code c -> Code <$> codeIn env c
  pure t {metadata = ms, node = n}

-- | Record a read of a fresh list: the list of a generator or of a
-- spread, or anything in the arguments of a use of a macro whose
-- signature the plugin rejects. Not for the operand of a Spread in a
-- pattern. See Note [Hygiene].
listRead :: Env -> LocatedN RdrName -> M ()
listRead env n = modify (\s -> s {foundReads = new : s.foundReads})
  where
    known = env.lists
    new =
      ListRead
        { list = n,
          origin = originIn env n,
          verdict = case known.reach of
            Skipped -> InSkippedForm
            Seen
              | Set.member (nameSpelling n) known.bound -> Reaches
              | otherwise -> NoPatternAround,
          qualifierOf = known.inQualifiers
        }

-- | A piece of metadata: its fields.
piece :: Env -> Piece -> M Piece
piece env p = (\fs -> p {fields = fs}) <$> traverse (term env) p.fields

-- | A checked loop: its lists and what it repeats. The binders of the
-- repeated term are shared by the copies.
loop :: Env -> Loop -> M Loop
loop env l = do
  (env', qs) <- mapAccumM qualifier env l.qualifiers
  r <- term (inRepeatedOf env') l.repeated
  pure MkLoop {at = l.at, qualifiers = qs, repeated = r}
  where
    inRepeatedOf e = e {lists = e.lists {inRepeated = l.at : e.lists.inRepeated}}
    inQualifierOf e = e {lists = e.lists {inQualifiers = l.at : e.lists.inQualifiers}}
    qualifier e q = case q of
      Generator p xs -> do
        xs' <- term (inQualifierOf e) xs
        pure (afterGenerator e p xs, Generator p xs')
      LetBindings ns -> pure (withFreshLists ns e, q)
    -- In a skipped form a generator over a fresh list is an error, so its
    -- loop variables get no error of their own.
    afterGenerator e p xs = case (xs.node, e.lists.reach) of
      (Bound (MkBound _ s), Skipped)
        | s == freshListSort ->
            let known = foldr Set.insert e.lists.reported (variables p)
             in e {lists = e.lists {reported = known}}
      _ -> e
    -- The variables of a pattern on a fresh list. Importing variablesOf
    -- from "Macrame.Internal.Pattern" would be a cycle.
    variables :: Term.Pattern -> [LexicalFastString]
    variables p = case p.form of
      Term.Var v -> [Term.spelling v]
      Term.As v q -> Term.spelling v : variables q
      _ -> []

-- | Which binding makes a fresh list, by its spelling.
originIn :: Env -> LocatedN RdrName -> ListOrigin
originIn env n = maybe InWherePart InLoopLet (Map.lookup (nameSpelling n) env.lists.made)

-- | How a name is spelled. See 'spellingOf'.
nameSpelling :: LocatedN RdrName -> LexicalFastString
nameSpelling n = spellingOf (rdrNameOcc (unLoc n))

-- | The scope after a loop's let: its fresh lists are known.
withFreshLists :: NameBindings -> Env -> Env
withFreshLists ns env = env {lists = env.lists {made = Map.union new env.lists.made}}
  where
    new =
      Map.fromList
        [ (nameSpelling b.placeholder, getLocA b.placeholder)
        | b <- nameBindings ns,
          FreshList _ <- [b.value]
        ]

-- | A raw loop, for scoping only. See Note [Hygiene].
unchecked :: Env -> LoopSyntax -> M ()
unchecked env l = do
  env' <- foldM qualifier env (map withoutSpreads l.qualifiers)
  case l.repeated of
    ElementSyntax e -> () <$ syntax env' (withoutSpreads e)
    EquationSyntax b -> () <$ syntax env' (withoutSpreads b)
    AlternativeSyntax m -> () <$ syntax env' (withoutSpreads m)
    SignatureSyntax s -> () <$ syntax env' (withoutSpreads s)
  where
    qualifier e (L _ q) = case q of
      BindStmt _ p xs -> hide (patNames p) e <$ syntax e xs
      -- Name bindings: nothing to scope.
      LetStmt _ bs -> pure (hide (groupNamesOf Map.empty bs) e)
      _ -> e <$ syntax e q

-- | Raw loop syntax with each @Spread xs@ in a pattern as the view
-- pattern @xs -> _@: the operand is a use of a name, not a binder. An
-- operand that is not a bare word gives @_@. Only for raw loops: in
-- module code @Spread@ is an ordinary name.
withoutSpreads :: forall a. (Data a) => a -> a
withoutSpreads x
  | Just Refl <- eqT @a @(LPat GhcPs),
    Just operand <- patSpread x =
      let wild = L (getLoc x) (WildPat noExtField)
          use n = L (noAnnSrcSpan (getLocA n)) (HsVar noExtField n)
       in case bareWord operand of
            Just n -> L (getLoc x) (ViewPat noAnn (use n) wild)
            Nothing -> wild
  | noSyntaxInside x = x
  | otherwise = gmapT withoutSpreads x

-- | Opaque code: its tree, then the holes not reached. It is rebuilt
-- only if something changed.
codeIn :: Env -> Code -> M Code
codeIn env c = do
  -- The holes of this code, in place of the outer code's.
  outer <- get
  put
    outer
      { holes = Map.fromList (zip [0 ..] (map (.term) c.holes)),
        visited = Set.empty,
        edited = Set.empty,
        spreadHoles =
          Set.fromList
            [i | (i, h) <- zip [0 ..] c.holes, h.site == SpreadSite PatternElements],
        changed = False
      }
  -- The tree, entering holes at their placeholders.
  s' <- case c.syntax of
    ExprSyntax e -> ExprSyntax <$> syntax env e
    TySyntax ty -> TySyntax <$> syntax env ty
    DeclsSyntax ds -> DeclsSyntax <$> syntax env ds
    AltSyntax a -> AltSyntax <$> syntax env a
  treeChanged <- gets (.changed)
  -- The holes not reached, with an empty scope.
  let empty =
        Env
          { scope = Map.empty,
            visibility = Visible,
            nameRole = env.nameRole,
            lists =
              env.lists
                { bound = Set.empty,
                  beforeGroup = Set.empty,
                  reach = Skipped
                }
          }
  traverse_ (enter empty) [0 .. length c.holes - 1]
  -- Rebuild if needed, and put the outer code's holes back.
  inner <- get
  let hs = zipWith (newHole inner.holes) [0 ..] c.holes
      holesChanged = not (Set.null inner.edited)
      c'
        | treeChanged = code c.writtenIn s' hs
        | holesChanged = withHoles hs c
        | otherwise = c
  put
    inner
      { holes = outer.holes,
        visited = outer.visited,
        edited = outer.edited,
        spreadHoles = outer.spreadHoles,
        changed = outer.changed || treeChanged || holesChanged
      }
  pure c'
  where
    newHole ts i h = Hole {site = h.site, term = Map.findWithDefault h.term i ts}

-- | Enter a hole, once.
enter :: Env -> Int -> M ()
enter env i = do
  s <- get
  case Map.lookup i s.holes of
    Just t | not (Set.member i s.visited) -> do
      put
        s
          { visited = Set.insert i s.visited,
            changed = False,
            foundSpreads = spreads s t ++ s.foundSpreads
          }
      t' <- case t.node of
        -- The operand of a Spread in a pattern is no read.
        Bound _ | Set.member i s.spreadHoles -> pure t
        _ -> term env t
      ch <- gets (.changed)
      modify $ \x ->
        x
          { holes = if ch then Map.insert i t' x.holes else x.holes,
            edited = if ch then Set.insert i x.edited else x.edited,
            changed = s.changed
          }
    _ -> pure ()
  where
    -- A Spread in a pattern, if the hole is its operand.
    spreads s t =
      [ PatternSpread
          { list = n,
            origin = originIn env n,
            repeatedBy = env.lists.inRepeated
          }
      | Set.member i s.spreadHoles,
        Bound (MkBound n _) <- [t.node]
      ]

-- Syntax

-- | GHC's tree, with a scope.
syntax :: forall a. (Data a) => Env -> a -> M a
syntax env x
  | Just Refl <- eqT @a @(LocatedN RdrName) = occur env env.nameRole x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = expr (withRole PlainUse env) x
  | Just Refl <- eqT @a @(LMatch GhcPs (LHsExpr GhcPs)) = match env x
  | Just Refl <- eqT @a @(GRHSs GhcPs (LHsExpr GhcPs)) = grhss env x
  | Just Refl <- eqT @a @(GRHS GhcPs (LHsExpr GhcPs)) = grhs env x
  | Just Refl <- eqT @a @(LPat GhcPs) = fst <$> runBinding (pat LookupOnly x) env
  | Just Refl <- eqT @a @(LHsBind GhcPs), isApart x = pure x
  | Just Refl <- eqT @a @(HsBindLR GhcPs GhcPs) = bind env x
  | Just Refl <- eqT @a @(Sig GhcPs) = signature env x
  | Just Refl <- eqT @a @(RuleDecl GhcPs) = rule env x
  | Just Refl <- eqT @a @(RuleBndr GhcPs) = gmapM (syntax (withRole BindingSite env)) x
  | Just Refl <- eqT @a @(LHsType GhcPs) = typ env x
  | Just Refl <- eqT @a @(LHsDecl GhcPs) = decl env x
  | Just Refl <- eqT @a @(FieldOcc GhcPs) = pure x
  | Just Refl <- eqT @a @(HsUntypedSplice GhcPs) = pure x
  | isFieldBind x = fieldUse env x
  | noSyntaxInside x = pure x
  | otherwise = gmapM (syntax env) x

-- | An expression: opaque forms, let and do here, the rest by its parts.
expr :: Env -> LHsExpr GhcPs -> M (LHsExpr GhcPs)
expr env le@(L l e)
  | opaqueExpr e = le <$ opaqueAt (getLocA le)
  | otherwise = case e of
      -- The group, then the body in its scope.
      HsLet {} -> do
        fs <- factsIn le
        L l . fst <$> runBinding (gmapM (letPart fs) e) env
      HsDo x flavour (L ls ss) -> case flavour of
        -- mdo is do { rec { all but the last }; the last }.
        MDoExpr _ -> do
          fs <- factsIn ss
          ns <- concat <$> traverse (stmtNames env) (take (length ss - 1) ss)
          env' <- introduceAll fs (groupStart env) ns
          L l . HsDo x flavour . L ls <$> syntax env' ss
        _ -> do
          (ss', _) <- stmts env mempty ss
          pure (L l (HsDo x flavour (L ls ss')))
      _ -> do
        when (hasWildcard e) (opaqueAt (getLocA le))
        L l <$> gmapM (syntax env) e

-- | A part of a let expression: the group extends the scope, the body
-- is walked in it.
letPart :: forall d. (Data d) => Facts -> d -> Binding d
letPart fs x
  | Just Refl <- eqT @d @(HsLocalBinds GhcPs) = Binding (\env -> letGroup env fs x)
  | Just Refl <- eqT @d @(LHsExpr GhcPs) = withScope (\env -> syntax env x)
  | otherwise = pure x

-- | The forms of an expression that are wholly opaque. See
-- Note [What is not renamed]. "Macrame.Internal.PatternSpread" uses it
-- too: a fresh list can't be bound inside these forms.
opaqueExpr :: HsExpr GhcPs -> Bool
opaqueExpr e = case e of
  HsProc {} -> True
  HsUntypedSplice {} -> True
  HsTypedSplice {} -> True
  HsTypedBracket {} -> True
  -- A quotation other than a name quote is QuotationInMacro, so it
  -- can't be met here. If it were, keeping the names would be safe.
  HsUntypedBracket _ q -> case q of
    VarBr {} -> False
    _ -> True
  _ -> False

-- | Whether a record wildcard is right under an expression or a
-- pattern: in its fields, or in a constructor pattern's arguments.
hasWildcard :: (Data a) => a -> Bool
hasWildcard = or . gmapQ (\c -> here c || or (gmapQ here c))
  where
    here :: (Data d) => d -> Bool
    here d
      | Just (f :: HsRecFields GhcPs (LPat GhcPs)) <- cast d = isJust f.rec_dotdot
      | Just (f :: HsRecFields GhcPs (LHsExpr GhcPs)) <- cast d = isJust f.rec_dotdot
      | otherwise = False

-- | A type: a splice is opaque.
typ :: Env -> LHsType GhcPs -> M (LHsType GhcPs)
typ env lt@(L l t) = case t of
  HsSpliceTy {} -> lt <$ opaqueAt (getLocA lt)
  _ -> L l <$> gmapM (syntax env) t

-- | A line placeholder of a declaration body is a hole. Any other
-- declaration splice is opaque.
decl :: Env -> LHsDecl GhcPs -> M (LHsDecl GhcPs)
decl env ld@(L l d) = case linePlaceholder ld of
  Just n -> ld <$ occur env PlainUse n
  Nothing -> case d of
    SpliceD {} -> ld <$ opaqueAt (getLocA ld)
    _ -> L l <$> gmapM (syntax env) d

-- | The placeholder of a line of a declaration body.
linePlaceholder :: LHsDecl GhcPs -> Maybe (LocatedN RdrName)
linePlaceholder ld = case ld of
  L _ (SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice))
    | L _ (HsVar _ n) <- e, isJust (placeholderIndex (unLoc n)) -> Just n
  _ -> Nothing

-- | A match: its patterns bind, left to right, over the patterns after
-- them and the right sides.
match :: Env -> LMatch GhcPs (LHsExpr GhcPs) -> M (LMatch GhcPs (LHsExpr GhcPs))
match env lm@(L l m) = case m of
  Match {m_ctxt = cx, m_grhss = g} -> do
    fs <- factsIn lm
    cx' <- syntax (withRole BindingSite env) cx
    let binding = traverse (pat (Introduce PatternBinder fs)) (matchPats m)
    (ps, env') <- runBinding binding env
    g' <- syntax env' g
    pure (L l (withMatchPats ps m) {m_ctxt = cx', m_grhss = g'})

-- | Right sides: the where group scopes over itself and every guard
-- and body.
grhss :: Env -> GRHSs GhcPs (LHsExpr GhcPs) -> M (GRHSs GhcPs (LHsExpr GhcPs))
grhss env g = case g of
  GRHSs {grhssGRHSs = rs, grhssLocalBinds = bs} -> do
    fs <- factsIn g
    (bs', env') <- letGroup env fs bs
    rs' <- syntax env' rs
    pure g {grhssGRHSs = rs', grhssLocalBinds = bs'}

-- | A guarded right side: the guards are statements, then the body.
grhs :: Env -> GRHS GhcPs (LHsExpr GhcPs) -> M (GRHS GhcPs (LHsExpr GhcPs))
grhs env g = case g of
  GRHS x guards body -> do
    after <- factsIn body
    (guards', env') <- stmts env after guards
    GRHS x guards' <$> syntax env' body

-- | A let or where group: its binders scope over the group and over
-- what the caller walks with the scope returned.
letGroup :: Env -> Facts -> HsLocalBinds GhcPs -> M (HsLocalBinds GhcPs, Env)
letGroup env fs bs = do
  ns <- groupNames env bs
  env' <- introduceAll fs (groupStart env) [(n, LetBinder) | n <- ns]
  let env''
        | any opaquePattern (groupPatterns bs) = possiblyBound env'
        | otherwise = env'
  bs' <- syntax env'' bs
  pure (bs', env'')

-- | A binding. Its names are in scope already, if they are binders.
bind :: Env -> HsBindLR GhcPs GhcPs -> M (HsBindLR GhcPs GhcPs)
bind env b = case b of
  FunBind {fun_id = n, fun_matches = ms} -> do
    n' <- occur env BindingSite n
    ms' <- syntax env ms
    pure b {fun_id = n', fun_matches = ms'}
  -- Kept as it is. Its holes are entered afterwards.
  PatSynBind _ psb -> b <$ patternSynonym env psb
  _ -> gmapM (syntax env) b

-- | Walk a pattern synonym declaration on its own. See
-- Note [Pattern synonyms].
patternSynonym :: Env -> PatSynBind GhcPs GhcPs -> M ()
patternSynonym env psb = modify (\s -> s {foundSynonyms = scoped s : s.foundSynonyms})
  where
    scoped s = scopingFrom (snd (runState walk (own s)))
    own s =
      (start ScopeOnly s.typeArguments (FreshCount 1) s.facts)
        { holes = s.holes,
          spreadHoles = s.spreadHoles
        }
    walk = do
      -- The parameters are the variables of the pattern. The equations
      -- of the where part don't see them.
      _ <- runBinding (pat (Introduce PatternBinder mempty) psb.psb_def) env
      syntax env psb.psb_dir

-- | A signature or a pragma: its names are signature names. A
-- SPECIALISE pragma with an expression has rule binders.
signature :: Env -> Sig GhcPs -> M (Sig GhcPs)
signature env s = case specialiseParts s of
  Just SpecialiseParts {binders = bs, expr = e, rebuild} -> do
    fs <- factsIn s
    env' <- introduceAll fs env [(n, PatternBinder) | n <- ruleBinders bs]
    bs' <- syntax env' bs
    rebuild bs' <$> specialised env' e
  Nothing -> gmapM (syntax (withRole InSignature env)) s

-- | The expression of a SPECIALISE pragma: the function at its head is
-- a signature name, the rest an expression.
specialised :: Env -> LHsExpr GhcPs -> M (LHsExpr GhcPs)
specialised env le@(L l e) = case e of
  HsVar x n -> L l . HsVar x <$> occur env InSignature n
  HsPar x inner -> L l . HsPar x <$> specialised env inner
  HsApp x f a -> (\f' a' -> L l (HsApp x f' a')) <$> specialised env f <*> syntax env a
  HsAppType x f t ->
    (\f' t' -> L l (HsAppType x f' t')) <$> specialised env f <*> syntax env t
  ExprWithTySig x f t ->
    (\f' t' -> L l (ExprWithTySig x f' t')) <$> specialised env f <*> syntax env t
  _ -> syntax env le

-- | A rule: its binders scope over both sides.
rule :: Env -> RuleDecl GhcPs -> M (RuleDecl GhcPs)
rule env r = do
  fs <- factsIn r
  env' <- introduceAll fs env [(n, PatternBinder) | n <- ruleBinders r]
  gmapM (syntax env') r

-- | The names a rule or a SPECIALISE pragma binds.
ruleBinders :: (Data a) => a -> [LocatedN RdrName]
ruleBinders x
  | Just (b :: RuleBndr GhcPs) <- cast x = case b of
      RuleBndr _ n -> [n]
      RuleBndrSig _ n _ -> [n]
  | Just (_ :: LHsExpr GhcPs) <- cast x = []
  | noSyntaxInside x = []
  | otherwise = concat (gmapQ ruleBinders x)

-- Statements

-- | Statements in order: the binders of each scope over the ones after
-- it, and over what the caller walks with the scope returned. The facts
-- are those of what comes after the statements.
stmts :: Env -> Facts -> [ExprLStmt GhcPs] -> M ([ExprLStmt GhcPs], Env)
stmts env after ss = case ss of
  [] -> pure ([], env)
  s : rest -> do
    fs <- (<> after) <$> factsIn ss
    (s', env') <- stmt env fs s
    (rest', env'') <- stmts env' after rest
    pure (s' : rest', env'')

-- | One statement, with the facts of its scope.
stmt :: Env -> Facts -> ExprLStmt GhcPs -> M (ExprLStmt GhcPs, Env)
stmt env fs (L l s) = case s of
  BindStmt x p e -> do
    e' <- syntax env e
    (p', env') <- runBinding (pat (Introduce PatternBinder fs) p) env
    pure (L l (BindStmt x p' e'), env')
  LetStmt x bs -> do
    (bs', env') <- letGroup env fs bs
    pure (L l (LetStmt x bs'), env')
  -- Each block from the scope before; what follows sees them all.
  ParStmt {} -> do
    (s', env') <- runBinding (gmapM (parallel env fs) s) env
    pure (L l s', env')
  -- using sees the scope before the statements, by the scope after.
  TransStmt {trS_stmts = inner, trS_using = using, trS_by = by} -> do
    using' <- syntax env using
    (inner', env') <- stmts env fs inner
    by' <- syntax env' by
    pure (L l s {trS_stmts = inner', trS_using = using', trS_by = by'}, env')
  -- All the binders of a rec block scope over all of it.
  RecStmt {recS_stmts = L li inner} -> do
    ns <- concat <$> traverse (stmtNames env) inner
    env' <- introduceAll fs (groupStart env) ns
    inner' <- syntax env' inner
    pure (L l s {recS_stmts = L li inner'}, env')
  _ -> (\s' -> (L l s', env)) <$> syntax env s

-- | The blocks of a parallel comprehension. The scope threaded through
-- is the union of what the blocks bind.
parallel :: forall d. (Data d) => Env -> Facts -> d -> Binding d
parallel outer fs x
  | Just Refl <- eqT @d @(ParStmtBlock GhcPs GhcPs) = Binding $ \acc -> do
      (x', inner) <- runBinding (gmapM block x) outer
      let joined =
            acc
              { scope = Map.union inner.scope acc.scope,
                lists = acc.lists {bound = Set.union inner.lists.bound acc.lists.bound}
              }
      pure (x', if inner.visibility == Visible then joined else possiblyBound joined)
  | noSyntaxInside x = pure x
  | otherwise = gmapM (parallel outer fs) x
  where
    block :: forall e. (Data e) => e -> Binding e
    block y
      | Just Refl <- eqT @e @[ExprLStmt GhcPs] = Binding (\env -> stmts env fs y)
      | otherwise = pure y

-- | The binders of a statement, for mdo and rec.
stmtNames :: Env -> ExprLStmt GhcPs -> M [(LocatedN RdrName, LocalBinder)]
stmtNames env (L _ s) = case s of
  BindStmt _ p _ -> pure [(n, PatternBinder) | n <- patNames p]
  LetStmt _ bs -> map (,LetBinder) <$> groupNames env bs
  _ -> concat <$> traverse (stmtNames env) (concat (gmapQ nested s))
  where
    nested :: (Data d) => d -> [ExprLStmt GhcPs]
    nested d
      | Just (y :: ExprLStmt GhcPs) <- cast d = [y]
      | Just (_ :: LHsExpr GhcPs) <- cast d = []
      | noSyntaxInside d = []
      | otherwise = concat (gmapQ nested d)

-- Groups

-- | The binders of a let or where group, one per spelling, in order.
-- Then the operands of its Spreads, which put their lists in scope.
-- Anything but 'HsLocalBinds' has none.
groupNames :: (Data d) => Env -> d -> M [LocatedN RdrName]
groupNames env d = do
  s <- get
  pure $
    [n | n@(L _ (Unqual o)) <- groupNamesOf s.holes d, not (hidden env o)]
      ++ [ n
         | Just bs <- [cast d],
           p <- groupPatterns bs,
           n <- patNames p,
           isJust (spreadList s (unLoc n))
         ]

-- | The binders of a group, with the holes of the code it is in. An
-- equation loop's function comes from its hole. Markers between
-- equations are not binders.
groupNamesOf :: (Data d) => Map Int Term -> d -> [LocatedN RdrName]
groupNamesOf hs d = case cast d of
  Just (HsValBinds _ (ValBinds _ bs _) :: HsLocalBinds GhcPs) ->
    nubBy sameSpelling (filter variable (concatMap one (bindsList bs)))
  _ -> []
  where
    one lb@(L _ b)
      | isApart lb = []
      | otherwise = case b of
          FunBind {fun_id = n}
            | Just i <- placeholderIndex (unLoc n) ->
                maybe [] loopFunction (Map.lookup i hs)
            | otherwise -> [n]
          PatBind {pat_lhs = p} -> patNames p
          _ -> []
    -- The function of an equation loop, checked or raw.
    loopFunction t = case t.node of
      Loop l
        | Code c <- l.repeated.node,
          DeclsSyntax [L _ (ValD _ FunBind {fun_id = n})] <- c.syntax ->
            [n]
      Unchecked l | EquationSyntax (L _ FunBind {fun_id = n}) <- l.repeated -> [n]
      _ -> []
    variable n = case unLoc n of
      r@(Unqual o) -> isVarOcc o && isNothing (placeholderIndex r)
      _ -> False
    sameSpelling a b = rdrNameOcc (unLoc a) == rdrNameOcc (unLoc b)

-- | The patterns of a group's pattern bindings.
groupPatterns :: HsLocalBinds GhcPs -> [LPat GhcPs]
groupPatterns bs = case bs of
  HsValBinds _ (ValBinds _ binds _) -> [p | L _ PatBind {pat_lhs = p} <- bindsList binds]
  _ -> []

-- Patterns

-- | Walking a pattern: the scope grows as binders are met.
newtype Binding a = Binding (Env -> M (a, Env))

runBinding :: Binding a -> Env -> M (a, Env)
runBinding (Binding f) = f

instance Functor Binding where
  fmap = liftM

instance Applicative Binding where
  pure x = Binding (\env -> pure (x, env))
  (<*>) = ap

instance Monad Binding where
  Binding m >>= k = Binding $ \env -> do
    (x, env') <- m env
    runBinding (k x) env'

-- | Walk something with the scope so far, without changing it.
withScope :: (Env -> M a) -> Binding a
withScope f = Binding (\env -> (,env) <$> f env)

-- | How a pattern's variables are met: as new binders, with the facts
-- of their scope, or as names of binders already in scope (a let
-- group, a rec block).
data PatMode = Introduce LocalBinder Facts | LookupOnly

pat :: forall d. (Data d) => PatMode -> d -> Binding d
pat m x
  | Just Refl <- eqT @d @(LPat GhcPs) = case x of
      L _ SplicePat {} -> Binding $ \env -> do
        opaqueAt (getLocA x)
        pure (x, possiblyBound env)
      L l p
        | hasWildcard p -> do
            withScope (\_ -> opaqueAt (getLocA x))
            p' <- patNode m p
            Binding (\env -> pure (L l p', possiblyBound env))
        | otherwise -> L l <$> patNode m p
  | isFieldBind x = fieldBinding m x
  | Just Refl <- eqT @d @(LHsExpr GhcPs) = withScope (\env -> syntax env x)
  | Just Refl <- eqT @d @(LHsType GhcPs) = withScope (\env -> syntax env x)
  | Just Refl <- eqT @d @(LocatedN RdrName) = withScope (\env -> occur env PlainUse x)
  | noSyntaxInside x = pure x
  | otherwise = gmapM (pat m) x

patNode :: PatMode -> Pat GhcPs -> Binding (Pat GhcPs)
patNode m p = case p of
  VarPat x n -> VarPat x <$> site m BindingSite n
  AsPat x n q -> AsPat x <$> site m BindingSite n <*> pat m q
  NPlusKPat x n a b c d -> (\n' -> NPlusKPat x n' a b c d) <$> site m BindingSite n
  ViewPat x e q ->
    ViewPat x <$> withScope (\env -> syntax (viewScope m env) e) <*> pat m q
  _ -> gmapM (pat m) p

-- | A binding site: a new binder in 'Introduce' mode, then the name.
site :: PatMode -> Role -> LocatedN RdrName -> Binding (LocatedN RdrName)
site m role n = Binding $ \env -> do
  env' <- case m of
    Introduce k fs -> introduce k fs env n
    LookupOnly -> gets (\s -> maybe env (`passedList` env) (spreadList s (unLoc n)))
  n' <- occur env' role n
  pure (n', env')

-- | The variables a pattern binds, in order. Not those in a view
-- expression or a type.
patNames :: (Data a) => a -> [LocatedN RdrName]
patNames x
  | Just (p :: Pat GhcPs) <- cast x = case p of
      VarPat _ n -> [n]
      AsPat _ n q -> n : patNames q
      NPlusKPat _ n _ _ _ _ -> [n]
      ViewPat _ _ q -> patNames q
      SplicePat {} -> []
      _ -> concat (gmapQ patNames p)
  | isFieldBind x = case fieldLabel x of
      Just label | punned x -> [punName label]
      _ -> concat (gmapQ patNames x)
  | Just (_ :: LHsExpr GhcPs) <- cast x = []
  | Just (_ :: LHsType GhcPs) <- cast x = []
  | noSyntaxInside x = []
  | otherwise = concat (gmapQ patNames x)

-- | Whether a pattern has a wildcard or a splice in it.
opaquePattern :: (Data a) => a -> Bool
opaquePattern x
  | Just (p :: Pat GhcPs) <- cast x = case p of
      SplicePat {} -> True
      _ -> hasWildcard p || or (gmapQ opaquePattern p)
  | Just (_ :: LHsExpr GhcPs) <- cast x = False
  | noSyntaxInside x = False
  | otherwise = or (gmapQ opaquePattern x)

-- Record fields

-- | Whether something is a field of a record construction, update or
-- pattern, of any type.
isFieldBind :: (Data a) => a -> Bool
isFieldBind x = typeRepTyCon (typeOf x) == typeRepTyCon (typeRep fieldBind)
  where
    fieldBind = Proxy @(HsFieldBind () ())

-- | Whether a field is punned. The parts of an 'HsFieldBind' are: the
-- annotation, the label, the right side, the pun flag.
punned :: (Data a) => a -> Bool
punned = gmapQi 3 (\c -> cast c == Just True)

-- | The label of a field, as written.
fieldLabel :: (Data a) => a -> Maybe (LocatedN RdrName)
fieldLabel = listToMaybe . gmapQi 1 names
  where
    names :: (Data d) => d -> [LocatedN RdrName]
    names d
      | Just n <- cast d = [n]
      | noSyntaxInside d = []
      | otherwise = concat (gmapQ names d)

-- | The spelling a pun binds or uses: its label, unqualified, at the
-- label's place.
punName :: LocatedN RdrName -> LocatedN RdrName
punName (L l r) = L l (Unqual (rdrNameOcc r))

-- | A pun written out as @label = n@. The parser's right side of a pun
-- is a variable: it gets the name given.
unpun :: forall a. (Data a) => LocatedN RdrName -> a -> a
unpun n = gmapT field
  where
    field :: forall d. (Data d) => d -> d
    field d
      | Just Refl <- eqT @d @Bool = False
      | Just Refl <- eqT @d @(LHsExpr GhcPs) = rename d
      | Just Refl <- eqT @d @(LPat GhcPs) = rename d
      | otherwise = d
    rename :: forall d. (Data d) => d -> d
    rename d
      | Just Refl <- eqT @d @(LocatedN RdrName) = n
      | noSyntaxInside d = d
      | otherwise = gmapT rename d

-- | A field of a construction or an update. A pun of a renamed binder
-- is written out.
fieldUse :: (Data a) => Env -> a -> M a
fieldUse env x
  | punned x, Just label <- fieldLabel x = unpunned x <$> occur env PunUse (punName label)
  | otherwise = gmapM rhs x
  where
    rhs :: forall d. (Data d) => d -> M d
    rhs d
      | Just Refl <- eqT @d @(LHsExpr GhcPs) = syntax env d
      | otherwise = pure d

-- | A field of a pattern. A pun binds its label's spelling, and is
-- written out when the binder is renamed.
fieldBinding :: (Data a) => PatMode -> a -> Binding a
fieldBinding m x
  | punned x,
    Just label <- fieldLabel x =
      unpunned x <$> site m PunBindingSite (punName label)
  | otherwise = gmapM rhs x
  where
    rhs :: forall d. (Data d) => d -> Binding d
    rhs d
      | Just Refl <- eqT @d @(LPat GhcPs) = pat m d
      | otherwise = pure d

-- | A punned field, after its name was looked up: written out if the
-- name changed.
unpunned :: (Data a) => a -> LocatedN RdrName -> a
unpunned x n = case fieldLabel x of
  Just label | unLoc n /= unLoc (punName label) -> unpun n x
  _ -> x

-- Facts

-- | What a scope holds that decides whether its binders keep their
-- names. See Note [What is not renamed].
data Facts = Facts {hasOpaque :: Bool, typeVariables :: Set LexicalFastString}

instance Semigroup Facts where
  a <> b =
    Facts
      { hasOpaque = a.hasOpaque || b.hasOpaque,
        typeVariables = a.typeVariables <> b.typeVariables
      }

instance Monoid Facts where
  mempty = Facts {hasOpaque = False, typeVariables = Set.empty}

-- | The facts of an opaque form.
opaqueFacts :: Facts
opaqueFacts = Facts {hasOpaque = True, typeVariables = Set.empty}

-- | Where facts are kept: a kind of node and its place. Nodes of two
-- kinds can share a place.
data Key = Key NodeKind RealSrcSpan
  deriving (Eq, Ord)

-- | The kinds of node whose facts are kept.
data NodeKind = ExprKey | MatchKey | StmtKey | BindKey | GrhsKey | PatKey | HoleKey
  deriving (Eq, Ord)

-- | The key of a node whose facts are kept, if it is one.
keyOf :: forall a. (Data a) => a -> Maybe Key
keyOf x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = at ExprKey (getLocA x)
  | Just Refl <- eqT @a @(LMatch GhcPs (LHsExpr GhcPs)) = at MatchKey (getLocA x)
  | Just Refl <- eqT @a @(ExprLStmt GhcPs) = at StmtKey (getLocA x)
  | Just Refl <- eqT @a @(LHsBind GhcPs) = at BindKey (getLocA x)
  | Just Refl <- eqT @a @(LGRHS GhcPs (LHsExpr GhcPs)) = at GrhsKey (getLocA x)
  | Just Refl <- eqT @a @(LPat GhcPs) = at PatKey (getLocA x)
  | Just Refl <- eqT @a @(LocatedN RdrName),
    isJust (placeholderIndex (unLoc x)) =
      at HoleKey (getLocA x)
  | otherwise = Nothing
  where
    at k s = case s of
      RealSrcSpan r _ -> Just (Key k r)
      _ -> Nothing

-- | Whether a node is an opaque form, or has a record wildcard right
-- under it. See Note [What is not renamed].
opaqueNode :: forall a. (Data a) => a -> Bool
opaqueNode x
  | Just Refl <- eqT @a @(HsExpr GhcPs) = opaqueExpr x || hasWildcard x
  | Just Refl <- eqT @a @(Pat GhcPs) = hasWildcard x
  | Just Refl <- eqT @a @(HsUntypedSplice GhcPs) = True
  | Just Refl <- eqT @a @(LHsDecl GhcPs) = case x of
      L _ SpliceD {} -> isNothing (linePlaceholder x)
      _ -> False
  | otherwise = False

-- | The facts of a name: a type variable counts.
nameFacts :: RdrName -> Facts
nameFacts r
  | isTvOcc o = Facts {hasOpaque = False, typeVariables = Set.singleton (spellingOf o)}
  | otherwise = mempty
  where
    o = rdrNameOcc r

-- | The facts of every kept node of a body, worked out once, bottom up.
gatherBody :: Term -> Map Key Facts
gatherBody t = snd (runState (gatherTerm t) Map.empty)

-- | Gathering facts: the kept nodes so far.
type Gather = State (Map Key Facts)

-- | The facts of a term, holes included.
gatherTerm :: Term -> Gather Facts
gatherTerm t = (<>) <$> terms (concatMap (.fields) t.metadata) <*> node
  where
    terms xs = mconcat <$> traverse gatherTerm xs
    node = case t.node of
      Ident i -> pure (nameFacts i.name)
      Lit _ -> pure mempty
      Unit -> pure mempty
      Bound _ -> pure mempty
      List xs -> terms xs
      Tuple a b cs -> terms (a : b : cs)
      Annotated e ty -> terms [e, ty]
      App f xs -> terms (f : toList xs)
      TypeForm x -> gatherTerm x
      Use u -> terms u.arguments
      ConsChain xs tl -> terms (toList xs ++ [tl])
      Node _ xs -> terms xs
      Spreading x -> gatherTerm x
      Unchecked l -> (<>) <$> gather Map.empty l.qualifiers <*> repeated l.repeated
      Loop l -> terms ([xs | Generator _ xs <- l.qualifiers] ++ [l.repeated])
      Code c -> do
        hs <- traverse (gatherTerm . (.term)) c.holes
        let indexed = Map.fromList (zip [0 ..] hs)
        s <- case c.syntax of
          ExprSyntax e -> gather indexed e
          TySyntax ty -> gather indexed ty
          DeclsSyntax ds -> gather indexed ds
          AltSyntax a -> gather indexed a
        pure (s <> mconcat hs)
    repeated r = case r of
      ElementSyntax e -> gather Map.empty e
      EquationSyntax b -> gather Map.empty b
      AlternativeSyntax m -> gather Map.empty m
      SignatureSyntax s -> gather Map.empty s

-- | The facts of some syntax, with the facts of its holes. Kept nodes
-- are recorded.
gather :: forall a. (Data a) => Map Int Facts -> a -> Gather Facts
gather hs x
  | opaqueNode x = pure opaqueFacts
  | otherwise = do
      f <- here
      traverse_ (\k -> modify (Map.insertWith (<>) k f)) (keyOf x)
      pure f
  where
    here
      | Just Refl <- eqT @a @(LocatedN RdrName) =
          pure $ case placeholderIndex (unLoc x) of
            Just i -> Map.findWithDefault mempty i hs
            Nothing -> nameFacts (unLoc x)
      | noSyntaxInside x = pure mempty
      | otherwise = mconcat <$> sequence (gmapQ (gather hs) x)

-- | The facts of something in the code being walked: kept nodes are
-- looked up, the rest worked out from their parts.
factsIn :: forall a. (Data a) => a -> M Facts
factsIn x
  | opaqueNode x = pure opaqueFacts
  | Just Refl <- eqT @a @(LocatedN RdrName) = case placeholderIndex (unLoc x) of
      Just i -> do
        kept <- lookupKey
        hs <- gets (.holes)
        let worked = maybe mempty factsOfHole (Map.lookup i hs)
            factsOfHole t = evalState (gatherTerm t) Map.empty
        pure (maybe worked id kept)
      Nothing -> pure (nameFacts (unLoc x))
  | isJust (keyOf x) = lookupKey >>= maybe parts pure
  | noSyntaxInside x = pure mempty
  | otherwise = parts
  where
    parts = mconcat <$> sequence (gmapQ factsIn x)
    lookupKey = case keyOf x of
      Just k -> Map.lookup k <$> gets (.facts)
      Nothing -> pure Nothing
