-- | The plugin record. Each hook handles one stage of compiling a
-- module, in the order GHC calls them: driver, parsed, renamed,
-- typechecked. The splice hook runs before each splice, in between.
module Macrame.Internal.Plugin
  ( -- * Plugin
    plugin,
  )
where

import Control.Monad (forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (fromRight, partitionEithers)
import Data.Foldable (toList)
import Data.IORef (readIORef)
import Data.List (nub, partition)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.FastString (fsLit)
import GHC.Data.StringBuffer (len, lexemeToString)
import GHC.Driver.Config.Diagnostic (initDiagOpts)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Main (getHscEnv)
import GHC.Hs
  ( GhcPs,
    GhcRn,
    GhcTc,
    HsGroup,
    HsModule (..),
    HsParsedModule (..),
    LHsExpr,
  )
import GHC.Iface.Env (lookupNameCache)
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Plugins
  ( CommandLineOption,
    Hsc,
    ModSummary (..),
    ParsedResult (..),
    Plugin (..),
    PsMessages (..),
    defaultPlugin,
    flagRecompile,
    getDynFlags,
    ml_hs_file,
  )
import GHC.Rename.Env (lookupTypeOccRn)
import GHC.Tc.Types (TcGblEnv (..), TcM)
import GHC.Tc.Utils.Monad
  ( failIfErrsM,
    getGblEnv,
    getTopEnv,
    recoverM,
    setErrCtxt,
    setSrcSpan,
    updTcRef,
  )
import GHC.Types.Error (MessageClass (..), isEmptyMessages)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Types.Name.Reader (GlobalRdrEnv, RdrName (..), rdrNameOcc)
import GHC.Types.Name.Set (extendNameSetList)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    containsSpan,
    getLoc,
    isSubspanOf,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    srcSpanFile,
    srcSpanFileName_maybe,
    unLoc,
  )
import GHC.Unit.Module (Module, ModuleName, moduleName)
import GHC.Utils.Logger (Logger, logMsg)
import GHC.Utils.Outputable (ppr, text, vcat, (<+>))
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Bodies
  ( ClauseBody (..),
    MacroBody (..),
    ReadBodies (..),
    clauseTable,
    readBodies,
  )
import Macrame.Internal.Capture (Captures (..), captured, capturedInSplice)
import Macrame.Internal.Check (TypeResolution)
import Macrame.Internal.Clause
  ( Collection (..),
    Definition (..),
    Group (..),
    Signature (..),
    Status (..),
    collect,
  )
import Macrame.Internal.Compat (isHomeModule)
import Macrame.Internal.Coverage (Coverage (..))
import Macrame.Internal.Describe (describeModule, typeArriving)
import Macrame.Internal.Description (Description)
import Macrame.Internal.Diagnostic
  ( Alternatives (..),
    BadPluginOption (..),
    Caught (..),
    Diagnostic (..),
    ResolutionMismatch (..),
    ResolutionProblem (UnreportedAmbiguity, UnseenCandidates, UnseenDefinition),
    SuspendedUseCompiled (..),
    UnknownType (..),
    UnknownTypeReason (..),
    Unseen (GeneratedAt),
    isError,
  )
import Macrame.Internal.Diagnostic qualified as Diagnostic
import Macrame.Internal.Expand
  ( Clause (..),
    Clauses (..),
    ExpandEnv (..),
    Rewritten (..),
    bindingSpans,
    expandModule,
    generatedType,
    limitsOf,
    selectorsOf,
  )
import Macrame.Internal.Heads (MacroHeads (..), ReadHeads (..), readHeads)
import Macrame.Internal.Hygiene (TypeArguments, scopingOf, typeArgumentsOf)
import Macrame.Internal.Load (LoadedMacros (..), dependencyFiles, load, needsOf)
import Macrame.Internal.Lookup (localMacroName)
import Macrame.Internal.NoCode (Code (..), SourceHash (..), codeOf, exposeKept, keepTable)
import Macrame.Internal.Operator (operatorDefinitions, operatorImports)
import Macrame.Internal.Options (Options (..), defaultOptions, parseOptions)
import Macrame.Internal.Pending
  ( FirstGroup (..),
    ImportUsed (..),
    Key (..),
    Lookup (..),
    Pending (..),
    forget,
    recall,
    remember,
  )
import Macrame.Internal.References
  ( Candidate (..),
    DefinedName,
    candidates,
    definedNameOf,
    exclusionsOf,
  )
import Macrame.Internal.Rename (importedGREs, lookUpGroup, markUsed)
import Macrame.Internal.Report (addToParsed, addToRenamed)
import Macrame.Internal.Resolve
  ( Fallback (..),
    GeneratedSplices (..),
    Resolved (..),
    Segment,
    Split (..),
    compareWith,
    generatedSplices,
    groupSegment,
    lastGroup,
    nextGroup,
    resolveAll,
    seenAt,
    segmentOf,
    segments,
    startGroups,
    suspends,
    uniqueNames,
  )
import Macrame.Internal.Scan (Owned (..), scan)
import Macrame.Internal.Scope (Entity (..), Resolution (..), toGlobal)
import Macrame.Internal.Signature
  ( Macros (..),
    Reading (..),
    ReadyMacro (..),
    SuspendedMacro (..),
    readModule,
    recorded,
  )
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Suspend (Edge (..), clauseEdges, closure, heldUses)
import Macrame.Internal.Table
  ( Ready (..),
    Stored,
    annotation,
    storedExtensions,
    tableOf,
    writtenName,
  )
import Macrame.Internal.Tags
  ( NameUse (..),
    ResolvedName (..),
    TagContext (..),
    TagTable (..),
    newTagTable,
    tagContext,
    typeModules,
  )
import Macrame.Internal.Term
  ( ClauseRef (..),
    Sorted (..),
    SourcePlace,
    Term (..),
    referents,
  )
import Macrame.Internal.Uses
  ( CheckedUses (..),
    ReadUses (..),
    checkUses,
    isOutermostUse,
    readUses,
  )
import Macrame.Internal.Walk (Owner (..), Use (..), walk)

-- | The plugin. Users load it with @-fplugin=Macrame@.
--
-- 'flagRecompile': the plugin is pure, but its options change its
-- output, so a change of @-fplugin-opt=Macrame:...@ must recompile.
plugin :: Plugin
plugin =
  defaultPlugin
    { driverPlugin = driver,
      parsedResultAction = parsed,
      renamedResultAction = renamed,
      typeCheckResultAction = typechecked,
      spliceRunAction = spliced,
      pluginRecompile = flagRecompile
    }

-- | Nothing happens before parsing. Keep it that way:
-- see Note [Static plugins] in "Macrame.Internal.Compat", GHC does not
-- run this hook reliably for a static plugin.
driver :: [CommandLineOption] -> HscEnv -> IO HscEnv
driver _ env = pure env

{- Note [Parser errors]

If the parser recorded errors, GHC still calls parsedResultAction (only
a parse that fails outright skips it). The plugin then does nothing and
returns the result as it is: the module may be cut short, and GHC
reports the parser's errors anyway. This hides a bad plugin option too,
until the parse errors are fixed.
-}

-- | Collect, check and expand macros. See Note [Parser errors].
--
-- Every path writes the module's pending state: see
-- Note [State between hooks] in "Macrame.Internal.Pending".
parsed :: [CommandLineOption] -> ModSummary -> ParsedResult -> Hsc ParsedResult
parsed opts ms result
  | not (isEmptyMessages result.parsedResultMessages.psErrors) = forgetting result
  | otherwise = case parseOptions opts of
      Left es ->
        forgetting $
          addToParsed
            (initDiagOpts ms.ms_hspp_opts)
            defaultOptions
            [BadPluginOption (MkBadPluginOption start e) | e <- NonEmpty.toList es]
            result
      Right o -> macros ms o result
  where
    start = moduleStart ms result
    forgetting r = liftIO (forget (keyOf ms)) >> pure r

-- | Collect the macro clauses, read the signatures, check the module
-- and expand the uses, with the macros of other modules they need. On
-- any error, the module stays as it is and GHC stops after parsing.
-- Otherwise the clauses are swapped for stubs, the uses for what they
-- expand to, and what the later hooks need is kept: the names the
-- plugin resolved, the names to keep alive, the module's macro table
-- and the files it depends on. With dump-expansions, the expanded
-- module is printed.
--
-- A suspended macro reports nothing: see Note [Suspension] in
-- "Macrame.Internal.Signature".
macros :: ModSummary -> Options -> ParsedResult -> Hsc ParsedResult
macros ms opts result = do
  -- Reading signatures and the tags in uses needs the imports. They are
  -- loaded only when some macro has a signature, when the module uses
  -- a macro, or under resolve-all.
  env <- getHscEnv
  reading <-
    if opts.resolveAll || any signed collection.groups || any isOutermostUse events
      then Just <$> liftIO (readModule env ms m collection split)
      else pure Nothing
  -- Heads, bodies and uses share one table of tags and macro names.
  parts <- case reading of
    Just r -> liftIO $ do
      let cx = tagContext env ms r split collection.decls
      ref <- newTagTable r
      heads <- readHeads cx ref ms r.macros
      -- Bodies are read against the macros already suspended. Then
      -- suspension spreads: see Note [Suspension] in
      -- "Macrame.Internal.Signature".
      let seeds = names (r.macros.suspended ++ heads.suspended)
      bodies <- readBodies cx ref ms r.macros collection.groups seeds scanned heads
      let resolveIn at = localMacroName cx (segmentOf cx.splices at)
          checkedNames =
            Set.fromList [b.heads.macro.definition.name | b <- bodies.macros]
          edges =
            bodies.edges ++ clauseEdges resolveIn checkedNames collection.groups events
          suspended = closure (seeds <> names bodies.suspended) edges
          unsuspended b = not (Set.member b.heads.macro.definition.name suspended)
          held = heldUses resolveIn suspended events
      used <- readUses cx ref events
      checked <-
        checkUses
          cx
          ref
          ms
          r.macros
          collection.groups
          suspended
          held
          collection.decls
          used
      let own = filter unsuspended bodies.macros
      let ownBodies =
            Map.fromListWith
              (++)
              [ (b.heads.macro.definition.name, map (.body.term) (toList b.bodies))
              | b <- own
              ]
      -- The types of this module's own reading, before loading: those
      -- of loaded clauses depend on what is cached. See
      -- Note [Table dependencies].
      before <- readIORef ref
      loaded <- load cx ref ms (needsOf ms.ms_mod ownBodies (map (.term) checked.uses))
      -- Described after loading: a loaded body can name descOf. This
      -- adds no dependency: a tag in a field type needs the module's own
      -- (:@), so GHC tracks it.
      let named =
            map (.term) checked.uses
              ++ concat (Map.elems ownBodies)
              ++ [cl.body | cs <- Map.elems loaded.table, cl <- toList cs.clauses]
          involvesDescOf = descOfEntity `elem` concatMap referents named
      descriptions <-
        if involvesDescOf
          then describeModule cx ref (bySpan checked.uses)
          else pure Map.empty
      table <- readIORef ref
      let learnedNames = recorded table.known []
      pure . Just $
        Parts
          { heads,
            bodies =
              ReadBodies
                { macros = filter unsuspended bodies.macros,
                  suspended = bodies.suspended,
                  diagnostics = bodies.diagnostics,
                  edges = bodies.edges
                },
            used,
            checked,
            suspended,
            heldUseSpans = held ++ checked.held,
            -- The local declarations learned after reading, through tags
            -- in heads, bodies and uses: their names are compared too,
            -- so a stand-in is never compiled silently. See
            -- Note [Stand-ins] in "Macrame.Internal.Expand".
            resolved = reverse (map (.resolved) table.resolved) ++ learnedNames,
            learnedNames,
            usedNames = reverse [n.resolved | n <- table.resolved, MarkedUsed <- [n.use]],
            loaded,
            dependsOn = table.tables <> homeTypes env before,
            descriptions,
            typeName = typeArriving cx
          }
    Nothing -> pure Nothing
  let suspended = maybe Set.empty (.suspended) parts
      held = maybe [] (.heldUseSpans) parts
      kept o = case o of
        InClausesOf g -> not (Set.member g suspended)
        InUse u -> u.at `notElem` held
        InModule -> True
      checkDiagnostics =
        concat
          [ NonEmpty.toList ps
          | Group {name, status = Broken ps} <- collection.groups,
            kept (InClausesOf name)
          ]
          ++ collection.stray
          ++ [o.diagnostic | o <- scanned, kept o.owner]
          ++ [o.diagnostic | Just r <- [reading], o <- r.diagnostics, kept o.owner]
          ++ concat
            [ [ o.diagnostic
              | o <- p.heads.diagnostics ++ p.bodies.diagnostics ++ p.used.diagnostics,
                kept o.owner
              ]
                ++ p.checked.diagnostics
                ++ p.loaded.diagnostics
            | Just p <- [parts]
            ]
      resolved = case reading of
        Nothing -> []
        Just r ->
          uniqueNames
            ( r.resolved
                ++ maybe [] (.resolved) parts
                ++ maybe [] (.resolved) rewritten
                ++ if opts.resolveAll
                  then resolveAll r.scopes split.splices collection.groups events
                  else []
            )
      -- Expansion runs only if there is no error so far, except a plain
      -- UnknownType: expansion may find that a use generates the type.
      -- Expansion's own errors stop the module too.
      rewritten
        | any isError (filter (not . deferred) checkDiagnostics) = Nothing
        | otherwise = Just (expandModule expansionEnv uses heldSet collection.decls)
      heldSet = Set.fromList [r | RealSrcSpan r _ <- held]
      ds =
        map
          (generatedType (moduleName ms.ms_mod) generated)
          checkDiagnostics
          ++ maybe [] (.diagnostics) rewritten
      expanded = m {hsmodDecls = maybe collection.decls (.decls) rewritten}
      changed = hpm {hpm_module = L l expanded}
      expansionEnv =
        ExpandEnv
          { table = maybe Map.empty (\p -> Map.union (local p) p.loaded.table) parts,
            here = ms.ms_mod,
            binders = binders <> maybe mempty (.loaded.binders) parts,
            limits = limitsOf opts,
            descriptions = maybe Map.empty (.descriptions) parts,
            -- Without parts there is no use to expand.
            typeName = maybe noUses (.typeName) parts,
            typeArguments = typeArgumentsOf ms.ms_hspp_opts,
            selectors = selectorsOf ms.ms_hspp_opts
          }
      noUses n = pprPanic "Macrame.Internal.Plugin.macros" (ppr n)
      local p = clauseTable ms.ms_mod source p.bodies.macros
      source = (\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf
      uses = maybe [] (.checked.uses) parts
      generated = maybe Map.empty (.generated) rewritten
      -- Only the names that can suspend a macro: those of signatures,
      -- and of the local declarations that signatures and tags lead to.
      -- An ambiguous tag, macro name or descOf type is the plugin's own
      -- error, and a name of resolve-all suspends nothing.
      suspending =
        filter
          suspends
          (uniqueNames (maybe [] (.resolved) reading ++ maybe [] (.learnedNames) parts))
      generatedHere = generatedSplices split.splices expanded.hsmodDecls
  if any isError ds
    then do
      liftIO (forget key)
      pure (addToParsed diagOpts opts ds result)
    else do
      dependencies <-
        liftIO (dependencyFiles env ms (maybe Set.empty (.dependsOn) parts))
      liftIO $
        remember
          key
          Pending
            { file,
              splices = split.splices,
              generatedSpliceSpans = generatedHere.spans,
              resolved,
              suspending,
              generated,
              standIns = maybe [] (.standIns) rewritten,
              groups = startGroups generatedHere,
              table = storedTable ms parts,
              firstGroup =
                Just
                  FirstGroup
                    { keep = namesToKeep ms.ms_mod parts,
                      imported = importsUsed ms.ms_mod parts
                    },
              dependencies,
              lookups =
                [ lk
                | Just p <- [parts],
                  lk <- bodyLookups (typeArgumentsOf ms.ms_hspp_opts) binders split p
                ],
              ownGroup = Set.empty,
              references = Map.empty,
              ownLandings = maybe [] (.recorded) rewritten,
              waiting = []
            }
      when opts.dumpExpansions $
        liftIO (dumpExpansion (hsc_logger env) (moduleName ms.ms_mod) expanded)
      pure (addToParsed diagOpts opts ds result {parsedResultModule = changed})
  where
    key = keyOf ms
    diagOpts = initDiagOpts ms.ms_hspp_opts
    hpm = result.parsedResultModule
    L l m = hpm.hpm_module
    collection = collect m.hsmodDecls
    events = walk m
    scanned = scan events
    split = segments collection.decls
    binders = bindingSpans events
    file = srcSpanFileName_maybe (moduleStart ms result)
    signed g = isJust g.signature
    names = Set.fromList . map (.name)
    -- Type modules of this package. Those of other packages don't
    -- change during a build.
    homeTypes hsc = Set.filter (isHomeModule hsc) . typeModules

-- | Whether a check error lets expansion run: a plain UnknownType.
deferred :: Diagnostic -> Bool
deferred d = case d of
  UnknownType p | NotDeclared <- p.reason -> True
  _ -> False

-- | The names of the module's bodies to look up after renaming, once
-- per clause, spelling and name space. See Note [Looking names up] in
-- "Macrame.Internal.Rename".
bodyLookups :: TypeArguments -> Set SourcePlace -> Split -> Parts -> [Lookup]
bodyLookups ta binders split p =
  [ l
  | b <- p.bodies.macros,
    let d = b.heads.macro.definition
        segment = segmentOf split.splices d.signature.at,
    (i, cb) <- zip [0 ..] (toList b.bodies),
    let clause = ClauseRef (occNameString d.name) i,
    l <- clauseLookups ta binders segment clause cb.body.term
  ]

-- | The names of one clause's body to look up.
clauseLookups ::
  TypeArguments -> Set SourcePlace -> Segment -> ClauseRef -> Term -> [Lookup]
clauseLookups ta binders segment clause t =
  [ Lookup {name = unLoc c.written, writtenSpace = c.writtenSpace, segment, clause}
  | c <- nubOrdOn key (candidates (exclusionsOf (scopingOf ta t) binders) t)
  ]
  where
    key c = (writtenName (unLoc c.written), c.writtenSpace)

-- | Print a module after expansion, as GHC prints its own dumps.
dumpExpansion :: Logger -> ModuleName -> HsModule GhcPs -> IO ()
dumpExpansion logger name m =
  logMsg logger MCOutput noSrcSpan $
    vcat [header, text "", ppr m, text ""]
  where
    header =
      text "==================== Macrame: expansion of"
        <+> ppr name
        <+> text "===================="

-- | Checked outermost uses, by span.
bySpan :: [Sorted] -> Map RealSrcSpan Term
bySpan us = Map.fromList [(r, s.term) | s <- us, RealSrcSpan r _ <- [s.term.at]]

-- | The heads, bodies and uses of a module, read and checked.
data Parts = Parts
  { heads :: ReadHeads,
    bodies :: ReadBodies,
    used :: ReadUses,
    checked :: CheckedUses,
    -- | Every suspended macro, after spreading.
    suspended :: Set OccName,
    -- | The outermost uses that involve a suspended macro, and those
    -- whose check was blocked. They get stand-ins, and the diagnostics
    -- the scan found in them are dropped.
    heldUseSpans :: [SrcSpan],
    -- | Every name resolved, to compare with GHC.
    resolved :: [Resolved],
    -- | The names of the local declarations learned after reading,
    -- through tags.
    learnedNames :: [Resolved],
    -- | The macro names and tags, to mark.
    usedNames :: [Resolved],
    -- | The macros of other modules, read.
    loaded :: LoadedMacros,
    -- | The modules whose files this module depends on. See
    -- Note [Table dependencies].
    dependsOn :: Set Module,
    -- | The local declarations descOf can read.
    descriptions :: Map OccName Description,
    -- | Resolve a type name that arrives during expansion.
    typeName :: LocatedN RdrName -> TypeResolution
  }

{- Note [Kept names]

GHC puts in the interface only exported values and those in tcg_keep.
A body of an exported macro can expand an unexported one, and a using
module reads its sort from its stub. So the stubs that bodies expand
or name are kept.

A constructor used only as a tag is unused once expansion erased the
tags, and GHC would warn about it and its type. So the constructors
this module defines and uses as tags are kept; that covers their types.
So are the macros the module's own uses expand or pass by name. See
Note [Names macros use] in "Macrame.Internal.Rename".

The names of this module that bodies refer to are kept too, by the
renamer hook: see Note [Looking names up] in "Macrame.Internal.Rename".

The renamer hook does it: GHC reports unused names before the
typechecker hook.

Without code generation GHC ignores tcg_keep: see
Note [Without code generation] in "Macrame.Internal.NoCode".
-}

-- | The names of this module to keep. See Note [Kept names].
namesToKeep :: Module -> Maybe Parts -> [Entity]
namesToKeep here parts = case parts of
  Nothing -> []
  Just p ->
    nub $
      [Entity here o | Edge _ o <- p.bodies.edges]
        ++ [c | r <- p.usedNames, Found c <- [r.found], c.home == here]

-- | The imported names the module used through macro names and tags,
-- to mark. See Note [Names macros use] in "Macrame.Internal.Rename".
importsUsed :: Module -> Maybe Parts -> [ImportUsed]
importsUsed here parts = case parts of
  Nothing -> []
  Just p ->
    nub
      [ ImportUsed {name = r.name, entity = c}
      | r <- p.usedNames,
        Found c <- [r.found],
        c.home /= here
      ]

-- | The module's macro table: every macro whose heads read and that
-- is not suspended. See Note [Macro tables] in "Macrame.Internal.Table".
storedTable :: ModSummary -> Maybe Parts -> Stored
storedTable ms parts =
  tableOf
    (storedExtensions ms.ms_hspp_opts)
    ((\b -> lexemeToString b (len b)) <$> ms.ms_hspp_buf)
    [ Ready {definition = h.macro.definition, complete = isComplete h.coverage}
    | Just p <- [parts],
      h <- p.heads.macros,
      not (Set.member h.macro.definition.name p.suspended)
    ]
    (maybe [] (.resolved) parts)
  where
    isComplete c = case c of
      Complete -> True
      Incomplete _ -> False

-- | The key of a module's pending state.
keyOf :: ModSummary -> Key
keyOf ms = Key {home = ms.ms_mod, source = ms.ms_hsc_src}

-- | The same key, from the typechecker's environment.
keyOfEnv :: TcGblEnv -> Key
keyOfEnv env = Key {home = env.tcg_mod, source = env.tcg_src}

-- | Line 1, column 1 of the module's file, where problems with the
-- whole module are reported. The file name is the one the user wrote,
-- also under CPP.
moduleStart :: ModSummary -> ParsedResult -> SrcSpan
moduleStart ms result = case getLoc result.parsedResultModule.hpm_module of
  RealSrcSpan s _ -> start (srcSpanFile s)
  UnhelpfulSpan _ -> maybe noSrcSpan (start . fsLit) (ml_hs_file ms.ms_location)
  where
    start f = mkSrcSpan (mkSrcLoc f 1 1) (mkSrcLoc f 1 1)

-- | Compare the names of this group's segment with GHC, see
-- Note [Checking with GHC] in "Macrame.Internal.Resolve", look the
-- names of the bodies up, see Note [Looking names up] in
-- "Macrame.Internal.Rename", and check names of this module's clauses
-- for capture, see Note [Captured names] in "Macrame.Internal.Capture".
-- Also report the operators (:\@) the group defines, and do
-- 'atFirstGroup'.
renamed ::
  [CommandLineOption] -> TcGblEnv -> HsGroup GhcRn -> TcM (TcGblEnv, HsGroup GhcRn)
renamed opts env group = do
  let key = keyOfEnv env
  pending <- liftIO (recall key)
  case pending of
    Nothing -> pure ()
    Just p0 -> do
      importWarnings <- atFirstGroup env p0.firstGroup
      let p = p0 {firstGroup = Nothing}
          ops = importWarnings ++ operatorDefinitions (moduleName env.tcg_mod) group
      -- Remember even with nothing to do: the entry carries the table
      -- to the typechecker hook.
      if null p.resolved && null p.lookups
        then do
          liftIO (remember key p)
          check opts env p.generated [] ops
        else do
          -- An empty group has no segment: see Note [Checking with GHC].
          let found = p.file >>= \f -> groupSegment f p.splices group
              (k, groups) = nextGroup found p.groups
              -- See Note [Generated splices] in "Macrame.Internal.Resolve".
              ready r = r.segment == k && lastGroup k groups
              (now, later) = partition ready p.resolved
              (p', gres) = lookUpGroup env.tcg_rdr_env k p {resolved = later, groups}
              checked
                | null p'.ownLandings && null p'.waiting =
                    Captures {errors = [], kept = [], unsettled = []}
                | otherwise = captured p'.references p'.waiting p'.ownLandings group
          markUsed env gres
          let p'' = p' {ownLandings = checked.kept, waiting = checked.unsettled}
          liftIO (remember key p'')
          check opts env p.generated now (checked.errors ++ ops)
  pure (env, group)

-- | At the first group: keep names alive, mark imports, and warn about
-- imports of (:\@). See Note [Names macros use] in
-- "Macrame.Internal.Rename".
atFirstGroup :: TcGblEnv -> Maybe FirstGroup -> TcM [Diagnostic]
atFirstGroup env first = case first of
  Nothing -> pure []
  Just f -> do
    -- A name of a later group is kept too: GHC gives it the unique
    -- already in the name cache.
    hsc <- getTopEnv
    let nameOf e = lookupNameCache (hsc_NC hsc) e.home e.occ
    ns <- liftIO (traverse nameOf f.keep)
    updTcRef env.tcg_keep (`extendNameSetList` ns)
    markUsed env (concatMap (importedGREs env.tcg_rdr_env) f.imported)
    pure (operatorImports env.tcg_rdr_env)

{- Note [Table dependencies]

GHC does not recompile a module when the macros it expanded change:
annotations don't count in what GHC compares for an import. So a
module depends, through tcg_dependent_files, on the files of every
module whose table it fetched (imported, or reached from a loaded
body), each user on its own. Also on the modules of this package whose
constructors and types its own tags and sorts were checked against:
after expansion nothing names them. Not those of loaded clauses: they
were checked in their own module, which recompiles when those change.
A module reached through a SOURCE import is compiled after this one:
only its boot file counts.

Both the interface file and the source, each if it exists: GHCi and
-fbyte-code recompile from source without writing the interface, and
GHC fails on a file that does not exist. Coarse: any change to such a
module recompiles the user.
-}

-- | Compare the names whose segment never got its last group, then
-- report any suspending name the plugin found ambiguous that nothing
-- reported, then any stand-in left:
-- see Note [Stand-ins] in "Macrame.Internal.Expand".
-- Add the macro table and the dependencies, and drop the module's
-- state. See Note [Macro tables] in "Macrame.Internal.Table" and
-- Note [Table dependencies].
--
-- Without code generation, the last steps keep the table in memory and
-- mark the kept values as exported. Anything that changes the table or
-- tcg_keep must come before them: see Note [Without code generation]
-- in "Macrame.Internal.NoCode".
typechecked :: [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
typechecked opts ms env = do
  let key = keyOfEnv env
  pending <- liftIO (recall key)
  liftIO (forget key)
  case pending of
    Nothing -> pure env
    Just p -> do
      -- Errors stop here: an ambiguous name is reported only if no
      -- comparison failed, and the stand-ins only if nothing else was.
      check opts env p.generated p.resolved []
      let unreported = mapMaybe (ambiguity (moduleName env.tcg_mod)) p.suspending
      check opts env p.generated [] unreported
      let survived =
            [ SuspendedUseCompiled (MkSuspendedUseCompiled s AfterTypechecking)
            | s <- p.standIns
            ]
      check opts env p.generated [] survived
      updTcRef env.tcg_dependent_files (p.dependencies ++)
      -- GHC drops the annotation without code. If it ever keeps it,
      -- the annotation wins.
      let env' = env {tcg_anns = annotation env.tcg_mod p.table : env.tcg_anns}
      case codeOf ms of
        Generated -> pure env'
        NotGenerated -> do
          liftIO (keepTable env.tcg_mod (SourceHash ms.ms_hs_hash) p.table)
          exposeKept env'

{- Note [Splices]

GHC runs a splice before the typechecker hook: an untyped one between
declaration groups or while it renames a group, a typed one or an
annotation while it typechecks. Just before it runs one, it calls
spliceRunAction with the splice's typechecked expression. The plugin
does two things there.

Captures: the code of a top-level splice (one of the source, or one an
expansion generated) is in no group. So the records of names that land
in it are matched here, against the expression's local variables and
those of its quotations, which GHC keeps renamed. See
Note [Captured names] in "Macrame.Internal.Capture". Nested splices are
left to their group. A nested splice in generated code carries its
root's span, so the hook checks it as top-level: same single error. A
record whose name is defined later in its segment waits: see
Note [Captured names].

Stand-ins: a splice can run before GHC reports the name that suspended
a macro:

- GHC resolves the name (a type a line of the module generates, or one
  a generated splice defines);
- the splice is in a type, class or instance declaration, which GHC
  renames before signatures;
- GHC's group sees fewer candidates than the plugin's segment.

So if a stand-in is inside the splice, the plugin reports the
suspending names of the splice's group and earlier ones, by position
(all of them if there are none), then stops the module. The stand-in
never runs. For each name:

- GHC found a definition the plugin did not see: the comparison's
  message;
- else the plugin found it ambiguous: the plugin's own message, the
  same for every kind of splice;
- else GHC can't resolve it either: GHC's own message, through its
  renamer.

Which name suspended which macro is not kept, so every name seen is
reported, not just those of the name's own group.

Limit: a name in a later group is not seen yet. If no name is seen, all
are reported, and GHC calls such a name "not in scope", even when a
splice between the two groups will define it: that splice has not run
yet.
-}

-- | Check a splice just before GHC runs it: captures in a top-level
-- splice, and stand-ins. See Note [Splices].
spliced :: [CommandLineOption] -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
spliced opts e = do
  env <- getGblEnv
  let key = keyOfEnv env
  pending <- liftIO (recall key)
  case pending of
    Nothing -> pure ()
    Just p -> do
      let at = getLocA e
          cuts = p.splices ++ p.generatedSpliceSpans
          -- Nested splices inside a top-level one count too: their code
          -- is in no group either.
          topLevel = case at of
            RealSrcSpan r _ -> any (`containsSpan` r) cuts
            UnhelpfulSpan _ -> False
          inside = [s | s <- p.standIns, s `isSubspanOf` at]
          matching = topLevel && not (null p.ownLandings)
      errors <-
        if matching
          then do
            let c = capturedInSplice p.references p.waiting p.ownLandings e
            liftIO (remember key p {ownLandings = c.kept, waiting = c.unsettled})
            pure c.errors
          else pure []
      if null inside
        then check opts env p.generated [] errors
        else do
          let (ours, ghcs) =
                judgeSuspending
                  (moduleName env.tcg_mod)
                  (generatedBy p.generated env.tcg_mod)
                  env.tcg_rdr_env
                  (seenAt cuts at p.suspending)
          -- GHC's renamer would report this name later, but GHC runs the
          -- splice first. Ask GHC now, at the name's place, without the
          -- splice's context.
          forM_ ghcs $ \r ->
            recoverM
              (pure ())
              (setErrCtxt [] (setSrcSpan r.at (void (lookupTypeOccRn r.name))))
          check opts env p.generated [] (errors ++ ours)
          failIfErrsM
          -- Still here: nothing was reported.
          check
            opts
            env
            p.generated
            []
            [SuspendedUseCompiled (MkSuspendedUseCompiled s BeforeSplice) | s <- inside]
  pure e

-- | Split the suspending names into the plugin's diagnostics and the
-- names GHC reports itself. A definition GHC found and the plugin did
-- not see comes first: the plugin can find only the fallback spelling
-- ambiguous while GHC finds the type. See Note [Splices].
judgeSuspending ::
  ModuleName ->
  (RdrName -> Entity -> Unseen) ->
  GlobalRdrEnv ->
  [Resolved] ->
  ([Diagnostic], [Resolved])
judgeSuspending m unseen rdrs = partitionEithers . map judge
  where
    judge r = case (compareWith m unseen rdrs r, ambiguity m r) of
      (Just d, _) | unseenByPlugin d -> Left d
      (_, Just a) -> Left a
      (Just d, Nothing) -> Left d
      (Nothing, Nothing) -> Right r
    unseenByPlugin d = case d of
      ResolutionMismatch p -> case p.problem of
        UnseenCandidates _ -> True
        UnseenDefinition _ -> True
        _ -> False
      _ -> False

-- | Compare names with GHC's environment and report the differences,
-- with the other errors given. The map has the names the lines of the
-- module define. Any error stops the module.
check ::
  [CommandLineOption] ->
  TcGblEnv ->
  Map DefinedName SrcSpan ->
  [Resolved] ->
  [Diagnostic] ->
  TcM ()
check opts env generated rs others = do
  dflags <- getDynFlags
  addToRenamed
    (initDiagOpts dflags)
    -- Bad options were reported when parsing, and then nothing is
    -- pending: this never falls back.
    (fromRight defaultOptions (parseOptions opts))
    (mapMaybe (compareWith (moduleName here) unseen env.tcg_rdr_env) rs ++ others)
  where
    here = env.tcg_mod
    unseen = generatedBy generated here

-- | A name the plugin found ambiguous, reported with the candidates it
-- found. GHC reports such a name in a signature, unless its group saw
-- fewer candidates than the plugin's segment: see
-- Note [Generated splices] in "Macrame.Internal.Resolve".
ambiguity :: ModuleName -> Resolved -> Maybe Diagnostic
ambiguity m r = case (r.found, r.fallback) of
  (Ambiguous e es, _) -> Just (reported r.name e es)
  (NotInScope, Just Fallback {name, found = Ambiguous e es}) -> Just (reported name e es)
  _ -> Nothing
  where
    reported n e es =
      ResolutionMismatch
        MkResolutionMismatch
          { at = r.at,
            name = n,
            inModule = m,
            problem = UnreportedAmbiguity (Alternatives (toGlobal e) (fmap toGlobal es))
          }

-- | Whether a line of the module generates what GHC found, for a name
-- the plugin did not find. A name written with another module's name
-- never counts.
generatedBy :: Map DefinedName SrcSpan -> Module -> RdrName -> Entity -> Unseen
generatedBy generated here n g
  | g.home == here,
    ours,
    Just at <- Map.lookup (definedNameOf (rdrNameOcc n)) generated =
      GeneratedAt at
  | otherwise = Diagnostic.NotGenerated
  where
    ours = case n of
      Unqual _ -> True
      Qual m _ -> m == moduleName here
      _ -> False
