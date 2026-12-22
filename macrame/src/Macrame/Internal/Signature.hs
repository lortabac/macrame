{-# LANGUAGE MultiWayIf #-}

-- | Reading the sorts of macro signatures, the synonyms they use and
-- the shapes they name, and checking the clauses against them.
--
-- See Note [Reading sorts], Note [Synonym unfolding] and
-- Note [Suspension].
module Macrame.Internal.Signature
  ( -- * Verdicts
    Verdict (..),
    Blocker (..),
    BlockReason (..),

    -- * Reading
    Known (..),
    emptyKnown,
    Anchor (..),
    gather,
    lookupEntity,
    readShape,
    shapesFrom,
    sortShapes,

    -- * Modules
    Macros (..),
    ReadyMacro (..),
    SuspendedMacro (..),
    Reading (..),
    readModule,
    recorded,

    -- * Imported macros
    Imported (..),
    importedMacroSort,

    -- * Internal

    -- | For the unit tests, which read signatures without GHC.
    gatherWith,
    localDeclared,
    markCycles,
    sources,
    verdictOf,
  )
where

import Data.Foldable (toList)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Core.TyCo.Rep (Type (..))
import GHC.Core.TyCon (TyCon)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Data.Maybe (MaybeErr (..))
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Driver.Env (HscEnv (..))
import GHC.Hs
  ( GhcPs,
    HsDecl (..),
    HsModule,
    LHsDecl,
    StandaloneKindSig (..),
    tyClDeclLName,
  )
import GHC.Iface.Env (lookupNameCache)
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Tc.Utils.Env (lookupGlobal_maybe)
import GHC.Types.Id (idType)
import GHC.Types.Name.Occurrence
  ( OccName,
    isDataOcc,
    isTcOcc,
    mkTyVarOccFS,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan (..),
    isSubspanOf,
    noSrcSpan,
    unLoc,
  )
import GHC.Types.TyThing (TyThing (..))
import GHC.Types.Var (VarBndr (..), isInvisibleForAllTyFlag)
import GHC.Unit.Module (Module, moduleUnit)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (empty, ppr, showPprUnsafe)
import Macrame.Internal.Clause
  ( Body (..),
    Collection (..),
    Definition (..),
    Equation (..),
    Group (..),
    Signature (..),
    Status (..),
    snippet,
  )
import Macrame.Internal.Declared
  ( Builtin (..),
    Constructor (..),
    CoreRead (..),
    DataDecl (..),
    Declared (DataType, NotAType, SourceOnly, Synonym, Unavailable),
    Form (..),
    Head (..),
    Lookup (..),
    Parameters (..),
    SynonymDecl (..),
    Written (..),
    builtin,
    declaredFromSyntax,
    fromCoreType,
    fromSigType,
    tyConDeclared,
    tyConEntity,
  )
import Macrame.Internal.Declared qualified as Declared
import Macrame.Internal.Diagnostic
  ( ArityProblem (..),
    BodyKind (..),
    ClauseArity (..),
    Diagnostic (..),
    MacroArityMismatch (..),
    MalformedShape (..),
    MalformedSignature (..),
    Mismatch (..),
    Place (..),
    ShapeProblem (..),
    Shown (..),
    SignatureDiffers (..),
    SignatureProblem (..),
    SortMismatch (..),
    SortProblem (..),
  )
import Macrame.Internal.Report (bodyFound)
import Macrame.Internal.Resolve
  ( Fallback (..),
    Resolved (..),
    Split (..),
    loadImports,
    resolveAt,
    segmentOf,
    uniqueNames,
  )
import Macrame.Internal.Scan (Owned (..))
import Macrame.Internal.Scope
  ( Entity (..),
    ImportSpec (..),
    Resolution (..),
    Scope,
    definedNames,
    importScope,
    staged,
    toGlobal,
  )
import Macrame.Internal.Sort
  ( Leaf (..),
    MacroSort (..),
    Result (..),
    ShapeDecl (..),
    Sort (..),
    SortVariable (..),
    Tag (..),
    arity,
    pprResult,
  )
import Macrame.Internal.Stub (sortsModule)
import Macrame.Internal.Walk (Owner (..))

{- Note [Reading sorts]

A macro's sort is read from its signature, at parse time:

- in its own module, from syntax. The plugin's resolver resolves the
  names. Local synonyms and data types come from syntax, imported ones
  from interfaces.
- in a module that imports it, from the type of its stub. All names
  are GHC's, and everything comes from interfaces.

Both go through Written (see Note [Written types] in
"Macrame.Internal.Declared"), so one reader serves both. A test checks
that both sides agree.

gather (IO) first looks up what each name the signatures reach
declares, into Known. Then reading is pure.

The sort names (Expr, Macro, :::, ...) are known by their entity in the
module of the sorts, with no lookup. Field and Constr are an ordinary
synonym and data type of that module.

Errors point at the anchor: the innermost part of the signature that
leads to the problem. Inside a synonym or a shape, the anchor stays at
the part of the signature that named it. So with type S = Show, the
message names S.

Shapes:

- A field that is not a sort makes its shape bad (FieldNotASort).
- A data type in a field is read as a shape.
- If this package declares it, its problems are reported under its own
  name. The user can fix it there.
- If another package declares it and it can't be a shape, the field is
  reported as not a sort. Say Int, whose field is Int#: the user can't
  change Int, and didn't write Int#.
- Only MalformedShape errors are replaced. Blockers and other errors (a
  Decls field) are kept.
- A type named in the signature itself, or as a tag, keeps its own
  message: there is no field to point at.
- A sibling home unit counts as another package.
- A field of a type of another package is reported once per shape, by
  its printed text. T Int Int gives one message, T Int [Int] gives two.
  Two types that print the same in an imported shape give one message,
  but both are still read.
- Each shape is read once per signature. A shape met again, or while it
  is being read, counts as fine there: if it is bad, the first reading
  reports it. So recursive shapes end, each bad shape is reported once,
  and the time is linear in the number of shapes.
- Exception: a bad type of another package met again in a field is
  reported again, as that field.
- Exception: a type whose errors were replaced is read again, once, when
  met outside a field. So its own errors show there.
- Gap: a type of another package that reads as fine only because of a
  cycle through a replaced type stays fine. The signature is in error
  anyway.
- Gap: with mutual recursion, that second reading can add a line. With
  Ping = Ping Pong Int and Pong = Pong Ping, both of another package,
  and W = W Pong, Macro (W -> Ping -> Expr) also says that Ping has a
  field Pong. The other lines are right.
-}

{- Note [Synonym unfolding]

A synonym is unfolded only when its head is read as a sort: at the top
of the signature, at a part of a Macro (...), or at a sort. Its
arguments replace its parameters, by position, and are not unfolded
then. A wildcard parameter drops its argument.

- A parameter applied to arguments takes them: with type Apply f = f
  Expr, Apply [] is [Expr], and Apply Pair is Pair Expr, as under
  LiberalTypeSynonyms.
- Arguments beyond the parameters go to the head of the right side:
  with type M = Macro, M Expr is Macro Expr.
- Wrong kinds: fewer arguments than parameters, or arguments given to
  a list, a tuple, (), an arrow, a forall or a context, whether a
  parameter or the right side is one (Apply ()). Arguments given to a
  form no sort can have (a kind signature, say) keep it such a form:
  it may be well kinded, and it is an error anyway.

Local synonyms in a cycle are found first, on the right sides as
written, kind signatures included. They are never unfolded. The others
form a DAG, so nested uses like Id (Id Expr) read fine.

Some loops show only after substitution. GHC rejects such a type:

- with type Ap f = f f, Ap Ap unfolds to itself. One unfolding at a
  head stops when it meets a type it met before: wrong kinds;
- with type Ap f = [f f], Ap Ap grows: [Ap Ap], [[Ap Ap]], ...

Three limits stop the rest. One unfolding at a head takes at most
maxChain steps, a sort nests at most maxDepth deep, and maxUnfolds
bounds the total, only to bound the time. A legal signature needs far
fewer: a synonym of pairs nested 14 deep takes 16383. Each limit gives
TooLarge, not a kind error: it says what happened. Only the first one
is reported.
-}

{- Note [Suspension]

Some problems in a signature are GHC's to report: a name not in scope,
or an ambiguous one. The plugin meets them first, at parse time. Then
it suspends the macro:

- it reports nothing about it;
- it drops its clauses unchecked;
- it keeps its signature and stub, so GHC reports the problem with its
  usual text.

A type name the plugin finds only as a data constructor is a promoted
constructor, not a suspension: see Note [Fallback spellings] in
"Macrame.Internal.Resolve".

Names not in scope or ambiguous are looked for before reading, in:

- the whole signature;
- every local synonym and data type it leads to;
- arguments that unfolding drops;
- the parts of forms no sort can have: kind signatures, contexts,
  foralls.

The same goes for the shape of a tag, and for a type of this module
that an imported macro's signature names (through a SOURCE import: it
is read from syntax).

Wrong kinds, cycles of synonyms, signatures too large to read, and
types the plugin can't load or find in the source are the plugin's
own errors, met while reading. Left to GHC, wrong kinds and cycles
would be reported only after GHC typechecked the declarations around
the uses, stand-ins included. If reading meets both a name to suspend
for and an error, suspension wins: the bad name may cause the error.

A suspended macro's diagnostics are dropped: those of its signature,
of its group, of its clauses, and those the walk found in them. If GHC
resolves the name after all, the check of names after renaming reports
it.

A macro is suspended too when its clauses expand a suspended macro, or
name one where a macro is needed, or when a body has a metadata tag
whose type GHC will reject. This spreads: if b names a and c names b,
a, b and c are all suspended. A variable bound in the clause is not a
macro. Macros passed as arguments are found while checking a body. In
a clause that is not checked, or whose macro has errors, any name of a
local macro counts. An imported macro is suspended when its signature
names a type of this module that has a name not in scope.

The outermost uses are checked against the whole set. A use that
expands or names a suspended macro, as its own macro, in a nested use
or anywhere in its arguments, is not checked: it reports nothing and
gets a stand-in. See Note [Stand-ins] in "Macrame.Internal.Expand".
-}

-- Verdicts

-- | The result of reading. The Applicative collects every blocker or
-- every diagnostic. Blockers win over diagnostics.
data Verdict a
  = Readable a
  | Blocked (NonEmpty Blocker)
  | Unreadable (NonEmpty Diagnostic)

instance Functor Verdict where
  fmap f v = case v of
    Readable a -> Readable (f a)
    Blocked b -> Blocked b
    Unreadable d -> Unreadable d

instance Applicative Verdict where
  pure = Readable
  vf <*> va = case (vf, va) of
    (Readable f, _) -> fmap f va
    (Blocked a, Blocked b) -> Blocked (a <> b)
    (Blocked a, _) -> Blocked a
    (Unreadable _, Blocked b) -> Blocked b
    (Unreadable a, Unreadable b) -> Unreadable (a <> b)
    (Unreadable a, Readable _) -> Unreadable a

-- | Why a macro is suspended. See Note [Suspension].
data Blocker = Blocker
  { -- | Nothing in a Core type.
    at :: Maybe SrcSpan,
    reason :: BlockReason
  }

-- | What GHC will report instead of the plugin.
data BlockReason
  = NameNotInScope RdrName
  | NameAmbiguous RdrName (NonEmpty Entity)
  | -- | A clause or a use names a suspended macro.
    InvolvesSuspended OccName

-- Known declarations

-- | What the reader knows. See Note [Reading sorts].
data Known = Known
  { -- | The module of the sorts.
    sorts :: Module,
    -- | The module being compiled.
    here :: Module,
    -- | What each type name met declares.
    declared :: Map Entity Declared,
    -- | The local synonyms in a cycle. See Note [Synonym unfolding].
    cyclic :: Set Entity
  }

-- | Nothing known yet, compiling this module.
emptyKnown :: Module -> Known
emptyKnown here =
  Known {sorts = sortsModule, here, declared = Map.empty, cyclic = Set.empty}

-- | The sort names, by their name in the module of the sorts.
data SortName = LeafName Leaf | DeclsName | MacroName | AnnotatedName

sortName :: OccName -> Maybe SortName
sortName o
  | not (isTcOcc o) = Nothing
  | otherwise = case occNameString o of
      "Expr" -> Just (LeafName ExprSort)
      "Ty" -> Just (LeafName TySort)
      "Var" -> Just (LeafName VarSort)
      "Con" -> Just (LeafName ConSort)
      "Str" -> Just (LeafName StrSort)
      "Decls" -> Just DeclsName
      "Macro" -> Just MacroName
      ":::" -> Just AnnotatedName
      _ -> Nothing

-- | Whether an entity needs no lookup: a sort name or a built-in type.
needsNoLookup :: Known -> Entity -> Bool
needsNoLookup known e = isSort || isJust (builtin e)
  where
    isSort = e.home == known.sorts && isJust (sortName e.occ)

-- | Look up what the entities declare, and what their declarations
-- lead to, from the interfaces. See Note [Reading sorts].
gather :: HscEnv -> Known -> [Entity] -> IO Known
gather env = gatherWith (lookupEntity env) (const Nothing)

-- | 'gather', with the lookup of an imported entity given, and local
-- declarations from syntax.
gatherWith ::
  (Monad m) =>
  (Entity -> m Lookup) ->
  (Entity -> Maybe Declared) ->
  Known ->
  [Entity] ->
  m Known
gatherWith lookupImported local = go
  where
    go known todo = case todo of
      [] -> pure known
      e : rest
        | Map.member e known.declared || needsNoLookup known e -> go known rest
        | Just d <- local e -> go (insert e d known) (rest ++ foundIn d)
        | otherwise -> do
            l <- lookupImported e
            let seeded = seed (insert e l.declares known) l.met
            go seeded.known (rest ++ seeded.local)
    insert e d known = known {declared = Map.insert e d known.declared}
    foundIn d = [e | r <- concatMap sources (writtenIn d), Found e <- [r.found]]

-- | What an imported entity declares.
lookupEntity :: HscEnv -> Entity -> IO Lookup
lookupEntity env e = do
  name <- lookupNameCache env.hsc_NC e.home e.occ
  r <- lookupGlobal_maybe env name
  pure $ case r of
    Succeeded (ATyCon tc) -> tyConDeclared tc
    Succeeded _ -> Lookup {declares = NotAType, met = []}
    Failed _ -> Lookup {declares = Unavailable, met = []}

-- | What 'seed' gives.
data Seeded = Seeded
  { known :: Known,
    -- | Entities of the module being compiled that Core met. Their
    -- declarations come from syntax, never from Core: Core may only
    -- know them through a boot file.
    local :: [Entity]
  }

-- | Add what some type constructors from Core declare, and what they
-- lead to.
seed :: Known -> [TyCon] -> Seeded
seed known tcs = case tcs of
  [] -> Seeded {known, local = []}
  tc : rest
    | Map.member e known.declared || needsNoLookup known e -> seed known rest
    | e.home == known.here ->
        let s = seed known rest in s {local = e : s.local}
    | otherwise ->
        let l = tyConDeclared tc
         in seed known {declared = Map.insert e l.declares known.declared} (l.met ++ rest)
    where
      e = tyConEntity tc

-- | The types written in a declaration.
writtenIn :: Declared -> [Written]
writtenIn d = case d of
  Synonym s -> [s.rhs]
  DataType t ->
    [k | KindOf k <- [t.parameters]] ++ concatMap (.fields) t.constructors
  _ -> []

-- | The names written in this module, inside a type, also inside forms
-- no sort can have.
sources :: Written -> [Resolved]
sources w = case w.form of
  Apply h args -> [r | Source r <- [h]] ++ concatMap sources args
  ListOf x -> sources x
  UnitOf -> []
  TupleOf a b cs -> concatMap sources (a : b : cs)
  Arrow a b -> sources a ++ sources b
  Forall xs -> concatMap sources xs
  Context xs -> concatMap sources xs
  Unsupported xs -> concatMap sources xs

-- | The local synonyms in a cycle. See Note [Synonym unfolding].
markCycles :: Module -> Map Entity Declared -> Set Entity
markCycles here m =
  Set.fromList
    (concat [es | CyclicSCC es <- stronglyConnComp [(e, e, edges s) | (e, s) <- local]])
  where
    local = [(e, s) | (e, Synonym s) <- Map.toList m, e.home == here]
    isLocalSynonym e = case Map.lookup e m of
      Just (Synonym _) -> e.home == here
      _ -> False
    edges s = [e | r <- sources s.rhs, Found e <- [r.found], isLocalSynonym e]

-- | The names not in scope or ambiguous, in a signature and in the
-- local declarations it leads to. See Note [Suspension].
scopeBlockers :: Known -> Written -> [Blocker]
scopeBlockers known w = go Set.empty (sources w)
  where
    go seen rs = case rs of
      [] -> []
      r : rest -> case r.found of
        Found e
          | e.home == known.here,
            Set.notMember e seen,
            Just d <- Map.lookup e known.declared ->
              go (Set.insert e seen) (rest ++ concatMap sources (writtenIn d))
          | otherwise -> go seen rest
        Ambiguous e es ->
          blockerAt r (NameAmbiguous r.name (e :| toList es)) : go seen rest
        NotInScope -> case r.fallback of
          Just Fallback {found = Found _} -> go seen rest
          Just Fallback {name, found = Ambiguous e es} ->
            blockerAt r (NameAmbiguous name (e :| toList es)) : go seen rest
          _ -> blockerAt r (NameNotInScope r.name) : go seen rest
    blockerAt r = Blocker (Just r.at)

-- Reading, with progress

-- | What reading one signature carries along. See Note [Reading sorts]
-- and Note [Synonym unfolding].
data Progress = Progress
  { -- | The shapes already read, or being read.
    shapesRead :: Set Entity,
    -- | The shapes read whose errors were all MalformedShape. Met again
    -- in a field, they are reported as that field.
    badShapes :: Set Entity,
    -- | The shapes of another package whose own errors were replaced by
    -- a field message. They are read again when met outside a field.
    dropped :: Set Entity,
    -- | For each shape, the fields of a type of another package already
    -- reported.
    fieldsReported :: Map Entity (Set FieldText),
    -- | How many more synonyms may be unfolded.
    fuel :: Int
  }

-- | A field as printed. Fields are reported once per shape by this.
newtype FieldText = FieldText String
  deriving (Eq, Ord)

-- | How many synonyms one signature may unfold in all. Only a time
-- bound. See Note [Synonym unfolding].
maxUnfolds :: Int
maxUnfolds = 1000000

-- | How many synonyms one unfolding at a head may take. See
-- Note [Synonym unfolding].
maxChain :: Int
maxChain = 1000

-- | How deep a sort may nest. See Note [Synonym unfolding].
maxDepth :: Int
maxDepth = 1000

-- | Reading that carries a 'Progress'. Its Applicative collects like
-- 'Verdict'. There is no Monad: '>>=' would stop at the first error,
-- and so disagree with '<*>', which collects them all. 'andThen' is
-- for the few places that must stop.
newtype Check a = Check (Progress -> (Verdict a, Progress))

instance Functor Check where
  fmap f (Check k) = Check $ \p -> let (v, p') = k p in (fmap f v, p')

instance Applicative Check where
  pure a = Check (\p -> (Readable a, p))
  Check kf <*> Check ka = Check $ \p ->
    let (vf, p1) = kf p
        (va, p2) = ka p1
     in (vf <*> va, p2)

-- | Go on with what was read.
andThen :: Check a -> (a -> Check b) -> Check b
andThen (Check k) next = Check $ \p -> case k p of
  (Readable a, p') -> let Check k' = next a in k' p'
  (Blocked b, p') -> (Blocked b, p')
  (Unreadable d, p') -> (Unreadable d, p')

-- | Run a reading.
run :: Check a -> Progress -> (Verdict a, Progress)
run (Check k) = k

-- | A verdict, with no progress.
verdict :: Verdict a -> Check a
verdict v = Check (\p -> (v, p))

-- | Read from the start. Once the synonyms take too many steps, every
-- later unfolding fails too: only the first such error is kept.
runCheck :: Check a -> Verdict a
runCheck (Check k) = case fst (k start) of
  Unreadable (d :| ds) -> Unreadable (d :| go (tooLarge d) ds)
  v -> v
  where
    go seen ds = case ds of
      [] -> []
      d : rest
        | tooLarge d -> if seen then go True rest else d : go True rest
        | otherwise -> d : go seen rest
    tooLarge d = case d of
      MalformedSignature MkMalformedSignature {problem = TooLarge} -> True
      MalformedShape MkMalformedShape {problem = FieldTooLarge} -> True
      _ -> False
    start =
      Progress
        { shapesRead = Set.empty,
          badShapes = Set.empty,
          dropped = Set.empty,
          fieldsReported = Map.empty,
          fuel = maxUnfolds
        }

-- The reader

-- | The part of the signature that errors point at. See
-- Note [Reading sorts].
newtype Anchor = Anchor Written

-- | Where errors point when there is no signature.
nowhere :: Anchor
nowhere = Anchor Written {at = Nothing, shown = empty, form = Unsupported []}

-- | The span of an anchor. A Core type has none: verdicts on Core
-- types are never shown to the user.
anchorSpan :: Anchor -> SrcSpan
anchorSpan (Anchor w) = fromMaybe noSrcSpan w.at

-- | Where a type is read.
data Where
  = -- | In the signature of this macro.
    InSignature RdrName
  | -- | In a field of this shape. The type is the whole field as
    -- written, also when reading a part of it.
    InField Entity Written

-- | What the reader carries.
data Env = Env
  { known :: Known,
    -- | The macro whose signature is read. Nothing for a shape read on
    -- its own.
    macro :: Maybe RdrName,
    -- | The span of the signature's type: parts inside it become
    -- anchors. Nothing for a shape read on its own or a Core type.
    signatureSpan :: Maybe SrcSpan,
    -- | How deep the current sort nests.
    depth :: Int
  }

-- | What a head means.
data Meaning
  = SortHead SortName
  | BuiltinHead Builtin
  | Declares Entity Declared
  | VariableHead SortVariable
  | PromotedHead
  | MissingHead BlockReason

meaning :: Known -> Head -> Meaning
meaning known h = case h of
  TypeVariable v -> VariableHead v
  Interface e -> ofEntity e
  Source r -> case r.found of
    Found e
      | isDataOcc e.occ -> PromotedHead
      | otherwise -> ofEntity e
    Ambiguous e es -> MissingHead (NameAmbiguous r.name (e :| toList es))
    NotInScope -> case r.fallback of
      Just Fallback {found = Found _} -> PromotedHead
      Just Fallback {name, found = Ambiguous e es} ->
        MissingHead (NameAmbiguous name (e :| toList es))
      _ -> MissingHead (NameNotInScope r.name)
  where
    ofEntity e
      | e.home == known.sorts, Just s <- sortName e.occ = SortHead s
      | Just b <- builtin e = BuiltinHead b
      | otherwise = Declares e (fromMaybe Unavailable (Map.lookup e known.declared))

-- | The name of a head, as written or as an unqualified name.
headName :: Head -> RdrName
headName h = case h of
  Source r -> r.name
  Interface e -> Unqual e.occ
  TypeVariable (SortVariable (LexicalFastString v)) -> Unqual (mkTyVarOccFS v)

-- | The sort of a macro, from the type of its signature. The name is
-- the macro's. See Note [Reading sorts].
readMacroSort :: Known -> RdrName -> Written -> Verdict MacroSort
readMacroSort known macro w = runCheck (readTop env (InSignature macro) w)
  where
    env = Env {known, macro = Just macro, signatureSpan = w.at, depth = 0}

-- | A data type read as a shape. Errors point at the anchor, if any.
-- The entity must be a data type, or a type a boot file declares.
readShape :: Known -> Maybe Anchor -> Entity -> Verdict ShapeDecl
readShape known anchor e =
  runCheck (shapeOf env Nothing (fromMaybe nowhere anchor) e)
  where
    env = Env {known, macro = Nothing, signatureSpan = Nothing, depth = 0}

-- | The verdict on a signature in the module being compiled: names
-- not in scope or ambiguous first, then the reading. See
-- Note [Suspension].
verdictOf :: Known -> RdrName -> Written -> Verdict MacroSort
verdictOf known macro w = case scopeBlockers known w of
  b : bs -> Blocked (b :| bs)
  [] -> readMacroSort known macro w

-- | The anchor for a part: the part itself if the signature has it.
anchorFor :: Env -> Anchor -> Written -> Anchor
anchorFor env anchor w = case (w.at, env.signatureSpan) of
  (Just s@(RealSrcSpan _ _), Just sig) | s `isSubspanOf` sig -> Anchor w
  _ -> anchor

-- | Suspend, pointing at the anchor.
blockAt :: Anchor -> BlockReason -> Check a
blockAt (Anchor w) r = verdict (Blocked (Blocker w.at r :| []))

-- | An error, pointing at the anchor.
failWith :: Diagnostic -> Check a
failWith d = verdict (Unreadable (d :| []))

-- | An error about a type that is not a sort. In a field, the error is
-- the shape's, except for a type the plugin can't read: that one is
-- the signature's, if there is one.
notASort :: Env -> Where -> Anchor -> SignatureProblem -> Check a
notASort env place anchor p = failWith $ case place of
  InSignature m -> signatureError m
  InField shape field -> case p of
    WrongKind _ -> shapeError shape (FieldWrongKind (Shown field.shown))
    CyclicSynonym n -> shapeError shape (FieldCyclicSynonym n)
    TooLarge -> shapeError shape FieldTooLarge
    Unloadable _ | Just m <- env.macro -> signatureError m
    NotInSource _ | Just m <- env.macro -> signatureError m
    _ -> fieldNotASort anchor shape field
  where
    signatureError m =
      MalformedSignature MkMalformedSignature {at = signatureAt, macro = m, problem = p}
    -- Too large is about the whole signature.
    signatureAt = case p of
      TooLarge | Just s <- env.signatureSpan -> s
      _ -> anchorSpan anchor
    shapeError shape problem =
      MalformedShape
        MkMalformedShape {at = anchorSpan anchor, shape = Unqual shape.occ, problem}

-- | Wrong kinds, shown at the anchor.
wrongKind :: Env -> Where -> Anchor -> Check a
wrongKind env place anchor@(Anchor w) =
  notASort env place anchor (WrongKind (Shown w.shown))

-- | A field of a shape that is not a sort.
fieldNotASort :: Anchor -> Entity -> Written -> Diagnostic
fieldNotASort anchor shape field =
  MalformedShape
    MkMalformedShape
      { at = anchorSpan anchor,
        shape = Unqual shape.occ,
        problem = FieldNotASort (Shown field.shown)
      }

-- | Whether the package being compiled declares the type: the user can
-- change it.
inThisPackage :: Known -> Entity -> Bool
inThisPackage known e = moduleUnit e.home == moduleUnit known.here

-- | Whether a diagnostic is a MalformedShape.
isMalformedShape :: Diagnostic -> Bool
isMalformedShape d = case d of
  MalformedShape _ -> True
  _ -> False

-- | Unfold the synonym at the head, until there is none. See
-- Note [Synonym unfolding].
unfold :: Env -> Where -> Anchor -> Written -> Check Written
unfold env place anchor = go [] maxChain
  where
    go seen steps w = case w.form of
      Apply h args
        | Declares e (Synonym s) <- meaning env.known h ->
            if
              | Set.member e env.known.cyclic ->
                  notASort env place anchor (CyclicSynonym (headName h))
              | steps <= 0 -> tooLarge
              | any (sameType w) seen -> wrongKind env place anchor
              | otherwise -> spend $ case expand s args of
                  Just body -> go (w : seen) (steps - 1) body
                  Nothing -> wrongKind env place anchor
      _ -> pure w
    tooLarge = notASort env place anchor TooLarge
    spend next = Check $ \p ->
      if p.fuel <= 0
        then let Check k = tooLarge in k p
        else let Check k = next in k p {fuel = p.fuel - 1}

-- | Whether two types are the same, as far as unfolding goes. Forms no
-- sort can have are never the same.
sameType :: Written -> Written -> Bool
sameType a b = case (a.form, b.form) of
  (Apply h as, Apply g bs) -> sameHead h g && all2 as bs
  (ListOf x, ListOf y) -> sameType x y
  (UnitOf, UnitOf) -> True
  (TupleOf x y zs, TupleOf x' y' zs') -> all2 (x : y : zs) (x' : y' : zs')
  (Arrow x y, Arrow x' y') -> sameType x x' && sameType y y'
  _ -> False
  where
    all2 xs ys = length xs == length ys && and (zipWith sameType xs ys)
    sameHead h g = case (headKey h, headKey g) of
      (Left x, Left y) -> x == y
      (Right x, Right y) -> x == y
      _ -> False
    headKey h = case h of
      Source MkResolved {found = Found e} -> Left e
      Interface e -> Left e
      _ -> Right (headName h)

-- | A synonym applied to arguments, unfolded once. Nothing on wrong
-- kinds. See Note [Synonym unfolding].
expand :: SynonymDecl -> [Written] -> Maybe Written
expand s args
  | length args < n = Nothing
  | otherwise = do
      body <- substitute (zip s.parameters args) s.rhs
      case drop n args of
        [] -> Just body
        extra -> applyTo body extra
  where
    n = length s.parameters

-- | A type applied to more arguments. Nothing on wrong kinds; a form no
-- sort can have stays one. See Note [Synonym unfolding].
applyTo :: Written -> [Written] -> Maybe Written
applyTo a more = case a.form of
  Apply h as -> Just a {form = Apply h (as ++ more)}
  Unsupported xs -> Just a {form = Unsupported (xs ++ more)}
  _ -> Nothing

-- | Put arguments in place of parameters. Nothing on wrong kinds. See
-- Note [Synonym unfolding].
substitute :: [(Maybe SortVariable, Written)] -> Written -> Maybe Written
substitute sub w = case w.form of
  Apply (TypeVariable v) bs | Just a <- lookup v named -> do
    bs' <- traverse go bs
    case bs' of
      [] -> Just a
      _ -> applyTo a bs'
  Apply h bs -> with (Apply h) bs
  ListOf x -> (\x' -> w {form = ListOf x'}) <$> go x
  UnitOf -> Just w
  TupleOf a b cs ->
    (\a' b' cs' -> w {form = TupleOf a' b' cs'}) <$> go a <*> go b <*> traverse go cs
  Arrow a b -> (\a' b' -> w {form = Arrow a' b'}) <$> go a <*> go b
  Forall xs -> with Forall xs
  Context xs -> with Context xs
  Unsupported xs -> with Unsupported xs
  where
    named = [(p, a) | (Just p, a) <- sub]
    go = substitute sub
    with f xs = (\ys -> w {form = f ys}) <$> traverse go xs

-- | The top of a signature: @Macro (...)@.
readTop :: Env -> Where -> Written -> Check MacroSort
readTop env place w = andThen (unfold env place anchor w) $ \u -> case u.form of
  Forall _ -> bad HasForall
  Context _ -> bad SignatureHasContext
  Arrow _ _ -> bad MisplacedArrow
  Apply h args -> case meaning env.known h of
    SortHead MacroName -> case args of
      [x] -> readMacroArgument env place anchor x
      _ -> wrongKind env place anchor
    Declares _ Unavailable -> bad (Unloadable (headName h))
    Declares e Declared.NotInSource -> bad (NotInSource (toGlobal e))
    MissingHead r -> blockAt anchor r
    _ -> bad NotMacroForm
  _ -> bad NotMacroForm
  where
    anchor = Anchor w
    bad = notASort env place anchor

-- | The argument of @Macro@: parameters and result.
readMacroArgument :: Env -> Where -> Anchor -> Written -> Check MacroSort
readMacroArgument env place anchor x =
  andThen (parts (anchorFor env anchor x) x) $ \ps -> case NonEmpty.reverse ps of
    Part lastAnchor r :| before ->
      MacroSort
        <$> traverse (\p -> readSort env place p.anchor p.written) (reverse before)
        <*> result lastAnchor r
  where
    -- Split at the arrows, after unfolding, on the right too.
    parts an w = andThen (unfold env place an w) $ \u -> case u.form of
      Arrow a b ->
        NonEmpty.cons (Part (anchorFor env an a) a) <$> parts (anchorFor env an b) b
      _ -> pure (Part an u :| [])
    result an r = case r.form of
      Apply h [] | SortHead DeclsName <- meaning env.known h -> pure ReturnsDecls
      _ -> Returns <$> readSort env place an r

-- | A part of a @Macro (...)@ argument, between arrows.
data Part = Part {anchor :: Anchor, written :: Written}

-- | A sort. See Note [Reading sorts].
readSort :: Env -> Where -> Anchor -> Written -> Check Sort
readSort env place outer w
  | env.depth > maxDepth = bad TooLarge
  | otherwise = andThen (unfold env place anchor w) $ \u -> case u.form of
      Forall _ -> bad HasForall
      Context _ -> bad SignatureHasContext
      Arrow _ _ -> bad MisplacedArrow
      Unsupported _ -> otherType
      ListOf x -> List <$> sub x
      UnitOf -> pure Unit
      TupleOf a b cs -> Tuple <$> sub a <*> sub b <*> traverse sub cs
      Apply h args -> case meaning env.known h of
        VariableHead v
          | null args -> pure (Variable v)
          | otherwise -> otherType
        SortHead s -> case (s, args) of
          (LeafName l, []) -> pure (Leaf l)
          (DeclsName, []) ->
            failWith . SortMismatch $
              MkSortMismatch {problem = DeclsNotAResult (anchorSpan anchor)}
          (MacroName, [x]) -> Macro <$> readMacroArgument deeper place anchor x
          (AnnotatedName, [a, b]) -> Annotated <$> sub a <*> sub b
          _ -> kinds
        BuiltinHead b -> case (b, args) of
          (ListType, [x]) -> List <$> sub x
          (UnitType, []) -> pure Unit
          (TupleType n, a : b' : cs)
            | length args == n -> Tuple <$> sub a <*> sub b' <*> traverse sub cs
          _ -> kinds
        Declares e d -> case d of
          DataType t -> andThen (takesParameters env (const place) anchor t) $ \p ->
            if not (null args) && not p
              then kinds
              else Shape e <$ shapeIn env place anchor e
          SourceOnly -> Shape e <$ shapeIn env place anchor e
          NotAType -> case anchor of
            Anchor Written {form = Apply ah _}
              | not (isVariable ah) -> bad (NotASort (headName ah))
            _ -> otherType
          Unavailable -> bad (Unloadable (headName h))
          Declared.NotInSource -> bad (NotInSource (toGlobal e))
          -- Can't happen: unfold either unfolds a synonym at the head or
          -- stops. Wrong kinds is the safe answer.
          Synonym _ -> kinds
        PromotedHead -> otherType
        MissingHead r -> blockAt anchor r
  where
    anchor = anchorFor env outer w
    deeper = env {depth = env.depth + 1}
    sub = readSort deeper place anchor
    bad = notASort env place anchor
    kinds = wrongKind env place anchor
    otherType = let Anchor a = anchor in bad (NotASortType (Shown a.shown))
    isVariable ah = case ah of
      TypeVariable _ -> True
      _ -> False

-- | Read a data type as a shape, once per signature. The place is
-- where the shape is named: Nothing for a shape read on its own. See
-- Note [Reading sorts].
shapeOf :: Env -> Maybe Where -> Anchor -> Entity -> Check ShapeDecl
shapeOf env place anchor e = Check $ \p ->
  if Set.member e p.shapesRead
    then (Readable ShapeDecl {name = e, tags = []}, p)
    else case run first p {shapesRead = Set.insert e p.shapesRead} of
      (v@(Unreadable ds), p')
        | all isMalformedShape ds ->
            (v, p' {badShapes = Set.insert e p'.badShapes})
      r -> r
  where
    first = case Map.lookup e env.known.declared of
      -- A shape read on its own reports its kind as a field.
      Just (DataType t) -> andThen (takesParameters env kindPlace anchor t) $ \p ->
        case [TypeParameters | p] ++ t.flaws of
          problem : _ -> malformed problem
          [] -> ShapeDecl e <$> traverse tag t.constructors
      Just SourceOnly -> malformed ThroughSourceImport
      -- Only data types and abstract types get here.
      _ -> error "Macrame.Internal.Signature.shapeOf: not a data type"
    kindPlace k = fromMaybe (InField e k) place
    tag c = Tag c.name <$> traverse (\f -> readSort env (InField e f) anchor f) c.fields
    malformed problem =
      failWith . MalformedShape $
        MkMalformedShape {at = anchorSpan anchor, shape = Unqual e.occ, problem}

-- | Read a data type as a shape, at this place. In a field, a type of
-- another package that can't be a shape gives a field message instead
-- of its own errors. See Note [Reading sorts].
shapeIn :: Env -> Where -> Anchor -> Entity -> Check ShapeDecl
shapeIn env place anchor e = case place of
  InField parent field
    | not (inThisPackage env.known e) -> Check $ \p ->
        let key = FieldText (showPprUnsafe field.shown)
            done = maybe False (Set.member key) (Map.lookup parent p.fieldsReported)
            report = Unreadable (fieldNotASort anchor parent field :| [])
            add = Map.insertWith Set.union parent (Set.singleton key)
            record q = q {fieldsReported = add q.fieldsReported}
         in if
              -- The parent has this error already. Still read e: a blocker
              -- or another error must not be lost.
              | done -> replaced (Readable ShapeDecl {name = e, tags = []}) id p
              -- e is read and bad already: just report the field.
              | Set.member e p.badShapes -> (report, record p)
              | otherwise -> replaced report record p
  _ -> Check $ \p ->
    -- A type whose errors were replaced by a field message is read
    -- again here, where the user named it, so its own errors show.
    run (shapeOf env (Just place) anchor e) $
      if Set.member e p.dropped
        then
          p
            { dropped = Set.delete e p.dropped,
              shapesRead = Set.delete e p.shapesRead,
              badShapes = Set.delete e p.badShapes,
              fieldsReported = Map.delete e p.fieldsReported
            }
        else p
  where
    -- Read e. If its errors are all MalformedShape, give v instead, and
    -- mark e as dropped.
    replaced v after p = case run (shapeOf env (Just place) anchor e) p of
      (Unreadable ds, p')
        | all isMalformedShape ds -> (v, after p' {dropped = Set.insert e p'.dropped})
      r -> r

-- | Whether a data type takes type parameters. A kind signature
-- written in this module is unfolded first, its errors at the place the
-- function gives for it. See 'Parameters'.
takesParameters :: Env -> (Written -> Where) -> Anchor -> DataDecl -> Check Bool
takesParameters env place anchor t = case t.parameters of
  NoParameters -> pure False
  HasParameters -> pure True
  KindOf k -> (\u -> binders u || hasVariables k) <$> unfold env (place k) anchor k
  where
    binders u = case u.form of
      Arrow _ _ -> True
      Forall _ -> True
      Context _ -> True
      _ -> False
    hasVariables w = case w.form of
      Apply (TypeVariable _) _ -> True
      Apply _ xs -> any hasVariables xs
      ListOf x -> hasVariables x
      UnitOf -> False
      TupleOf a b cs -> any hasVariables (a : b : cs)
      Arrow a b -> hasVariables a || hasVariables b
      Forall xs -> any hasVariables xs
      Context xs -> any hasVariables xs
      Unsupported xs -> any hasVariables xs

-- Modules

-- | The macros of a module, read.
data Macros = Macros
  { ready :: [ReadyMacro],
    suspended :: [SuspendedMacro],
    -- | Every shape the ready macros reach.
    shapes :: Map Entity ShapeDecl
  }

-- | A macro with no problem, and its sort.
data ReadyMacro = ReadyMacro {definition :: Definition, sort :: MacroSort}

-- | A macro left to GHC. See Note [Suspension].
data SuspendedMacro = SuspendedMacro {name :: OccName, blockers :: NonEmpty Blocker}

-- | What reading a module gives.
data Reading = Reading
  { -- | One scope per segment.
    scopes :: NonEmpty Scope,
    -- | The same, without the @{-# SOURCE #-}@ imports.
    batchScopes :: NonEmpty Scope,
    -- | What the @{-# SOURCE #-}@ imports bring.
    sourceScope :: Scope,
    known :: Known,
    macros :: Macros,
    -- | The errors found while reading, each about one macro.
    diagnostics :: [Owned],
    -- | The names written in signatures, and in the local declarations
    -- they reach, to compare with GHC.
    resolved :: [Resolved]
  }

-- | A macro with a signature, and the signature's type.
data SignedMacro = SignedMacro
  { group :: Group,
    signature :: Signature,
    written :: Written
  }

-- | What became of one macro.
data Outcome
  = Ready ReadyMacro
  | Suspended SuspendedMacro
  | -- | With the errors found while reading. The group's own errors
    -- are reported elsewhere.
    NotReady [Owned]

-- | Load the imports, resolve and read every signature, and check
-- each macro against its signature.
readModule :: HscEnv -> ModSummary -> HsModule GhcPs -> Collection -> Split -> IO Reading
readModule env ms m collection split = do
  imports <- loadImports env ms m
  let batchScopes = staged ms.ms_mod split.parts [i | i <- imports, not i.source]
      sourceScope = importScope [i | i <- imports, i.source]
      scopes = fmap (<> sourceScope) batchScopes
      res n = resolveAt scopes (segmentOf split.splices (getLocA n)) n
      here = ms.ms_mod
      signed =
        [ SignedMacro {group = g, signature = s, written = fromSigType res s.written}
        | g <- collection.groups,
          Just s <- [g.signature]
        ]
      roots = [e | sm <- signed, r <- sources sm.written, Found e <- [r.found]]
      source = (\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf
  gathered <-
    gatherWith
      (lookupEntity env)
      (localDeclared here res collection.decls)
      (emptyKnown here)
      roots
  let known = gathered {cyclic = markCycles here gathered.declared}
      outcomes = map (outcome known source) signed
      ready = [r | Ready r <- outcomes]
  pure
    Reading
      { scopes,
        batchScopes,
        sourceScope,
        known,
        macros =
          Macros
            { ready,
              suspended = [s | Suspended s <- outcomes],
              shapes = reachedShapes known (map (.sort) ready)
            },
        diagnostics = concat [ds | NotReady ds <- outcomes],
        resolved = recorded known (map (.written) signed)
      }

-- | What a local entity declares, from the module's declarations, for
-- 'gatherWith'. Nothing for an entity of another module. A local name
-- with no type declaration (a class's associated type, a @type data@
-- constructor) declares no data type. A type the declarations don't
-- define at all is 'Declared.NotInSource': only Core, through a boot
-- file, names one.
localDeclared ::
  Module -> (LocatedN RdrName -> Resolved) -> [LHsDecl GhcPs] -> Entity -> Maybe Declared
localDeclared here res decls e
  | e.home /= here = Nothing
  | Just d <- Map.lookup e.occ tycl = Just (fromSyntax d)
  | isTcOcc e.occ, e.occ `notElem` definedNames decls = Just Declared.NotInSource
  | otherwise = Just NotAType
  where
    fromSyntax = declaredFromSyntax here res (Map.lookup e.occ kinds)
    tycl =
      Map.fromList
        [(rdrNameOcc (unLoc (tyClDeclLName d)), d) | L _ (TyClD _ d) <- decls]
    kinds =
      Map.fromList
        [ (rdrNameOcc (unLoc n), k)
        | L _ (KindSigD _ (StandaloneKindSig _ n k)) <- decls
        ]

-- | Read one macro's signature and check the macro. The string is the
-- module's source, for the text of bodies.
outcome :: Known -> Maybe String -> SignedMacro -> Outcome
outcome known source sm = case verdictOf known macro sm.written of
  Blocked bs -> Suspended SuspendedMacro {name = sm.group.name, blockers = bs}
  Unreadable ds -> notReady (toList ds)
  Readable ms -> case sm.group.status of
    Broken _ -> NotReady []
    Checked d -> case arityCheck d ms ++ kindCheck d ms of
      [] -> Ready ReadyMacro {definition = d, sort = ms}
      ds -> notReady ds
  where
    notReady ds = NotReady [Owned (InClausesOf sm.group.name) d | d <- ds]
    macro = unLoc sm.signature.name
    arityCheck d ms
      | arity ms == d.arity = []
      | otherwise =
          [ MacroArityMismatch
              MkMacroArityMismatch
                { macro,
                  problem =
                    SignatureDiffers
                      MkSignatureDiffers
                        { signature = sm.signature.at,
                          parameters = arity ms,
                          clause = ClauseArity {at = first.at, patterns = d.arity}
                        }
                }
          ]
      where
        first = NonEmpty.head d.equations
    kindCheck d ms
      | fits d.kind ms.result = []
      | otherwise =
          [ SortMismatch
              MkSortMismatch
                { problem =
                    Mismatch
                      MkMismatch
                        { at = bodySpan body,
                          place = InClauseBody macro,
                          expected = Shown (pprResult ms.result),
                          found = bodyFound d.kind (codeText source body)
                        }
                }
          ]
      where
        body = (NonEmpty.head d.equations).body
    fits k r = case (k, r) of
      (DeclarationsBody, ReturnsDecls) -> True
      (TypeBody, Returns (Leaf TySort)) -> True
      (ExpressionBody, Returns _) -> True
      _ -> False

bodySpan :: Body -> SrcSpan
bodySpan b = case b of
  ExprBody e -> getLocA e
  DeclsBody s _ -> s
  TyBody s _ -> s

-- | The text of a body for a message: its source on one line, cut
-- after 40 characters. Without the source, GHC's printing of it.
codeText :: Maybe String -> Body -> String
codeText source b = snippet source (bodySpan b) printed
  where
    printed = case b of
      ExprBody e -> ppr e
      DeclsBody _ ds -> ppr ds
      TyBody _ t -> ppr t

-- | The shapes that some sorts reach, read.
reachedShapes :: Known -> [MacroSort] -> Map Entity ShapeDecl
reachedShapes known = shapesFrom known . concatMap macroSortShapes

-- | Some shapes, and the shapes their fields reach, read. A shape that
-- can't be read is left out.
shapesFrom :: Known -> [Entity] -> Map Entity ShapeDecl
shapesFrom known = go Map.empty
  where
    go acc es = case es of
      [] -> acc
      e : rest
        | Map.member e acc -> go acc rest
        | otherwise -> case readShape known Nothing e of
            Readable d -> go (Map.insert e d acc) (rest ++ concatMap fieldShapes d.tags)
            _ -> go acc rest
    fieldShapes t = concatMap sortShapes t.fields

-- | The shapes a sort names directly.
sortShapes :: Sort -> [Entity]
sortShapes s = case s of
  Shape e -> [e]
  List x -> sortShapes x
  Tuple a b cs -> concatMap sortShapes (a : b : cs)
  Annotated a b -> sortShapes a ++ sortShapes b
  Macro ms -> macroSortShapes ms
  _ -> []

-- | The shapes a macro sort names directly.
macroSortShapes :: MacroSort -> [Entity]
macroSortShapes ms =
  concatMap sortShapes ms.parameters ++ case ms.result of
    Returns s -> sortShapes s
    ReturnsDecls -> []

-- | The names to compare with GHC: those written as unqualified or
-- qualified names in the signatures and in the local declarations
-- they reach. One per position.
recorded :: Known -> [Written] -> [Resolved]
recorded known ws =
  uniqueNames [r | r <- concatMap sources (ws ++ local), plain r.name]
  where
    local =
      concat [writtenIn d | (e, d) <- Map.toList known.declared, e.home == known.here]
    plain r = case r of
      Unqual _ -> True
      Qual _ _ -> True
      _ -> False

-- | An imported macro's sort, and what was learned reading it.
data Imported = Imported {known :: Known, verdict :: Verdict MacroSort}

-- | The sort of an imported macro, from the type of its stub. Its
-- outer foralls are dropped: their variables are the sort variables.
-- The function gives what a local entity declares, from syntax. A
-- verdict that is not 'Readable' means the value is not a real macro,
-- or names a type the plugin can't read. See Note [Reading sorts].
importedMacroSort ::
  HscEnv -> (Entity -> Maybe Declared) -> Known -> Entity -> IO Imported
importedMacroSort env local known e = do
  name <- lookupNameCache env.hsc_NC e.home e.occ
  r <- lookupGlobal_maybe env name
  case r of
    Succeeded (AnId i) -> do
      let c = fromCoreType (dropForalls (idType i))
          s = seed known c.met
      -- Types of this module that the stub's type mentions, through a
      -- SOURCE import: read from syntax, as tags read them.
      gathered <- gatherWith (lookupEntity env) local s.known s.local
      let known' = gathered {cyclic = markCycles known.here gathered.declared}
      pure Imported {known = known', verdict = readMacroSort known' macro c.written}
    _ -> pure Imported {known, verdict = Unreadable (unloadable :| [])}
  where
    unloadable =
      MalformedSignature
        MkMalformedSignature {at = noSrcSpan, macro, problem = Unloadable macro}
    macro = Unqual e.occ
    dropForalls t = case t of
      ForAllTy (Bndr _ flag) body | isInvisibleForAllTyFlag flag -> dropForalls body
      _ -> t
