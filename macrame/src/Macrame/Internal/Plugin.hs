-- | The plugin record. Each hook handles one stage of compiling a
-- module, in the order GHC calls them: driver, parsed, renamed,
-- typechecked.
module Macrame.Internal.Plugin
  ( -- * Plugin
    plugin,
  )
where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Either (fromRight)
import Data.IORef (readIORef)
import Data.List (partition)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Diagnostic (initDiagOpts)
import GHC.Driver.Env (hsc_logger)
import GHC.Driver.Main (getHscEnv)
import GHC.Hs (GhcPs, GhcRn, HsGroup, HsModule (..), HsParsedModule (..))
import GHC.Plugins
  ( CommandLineOption,
    Hsc,
    HscEnv,
    ModSummary (..),
    ParsedResult (..),
    Plugin (..),
    PsMessages (..),
    defaultPlugin,
    flagRecompile,
    getDynFlags,
    ml_hs_file,
  )
import GHC.Tc.Types (TcGblEnv (..), TcM)
import GHC.Types.Error (MessageClass (..), isEmptyMessages)
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan (..),
    getLoc,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    srcSpanFile,
    srcSpanFileName_maybe,
  )
import GHC.Unit.Module (ModuleName, moduleName)
import GHC.Utils.Logger (Logger, logMsg)
import GHC.Utils.Outputable (ppr, text, vcat, (<+>))
import Macrame.Internal.Bodies (MacroBody (..), ReadBodies (..), readBodies)
import Macrame.Internal.Clause
  ( Collection (..),
    Definition (..),
    Group (..),
    Status (..),
    collect,
  )
import Macrame.Internal.Diagnostic
  ( BadPluginOption (..),
    Diagnostic (..),
    isError,
  )
import Macrame.Internal.Expand
  ( ExpandEnv (..),
    Rewritten (..),
    bindingSpans,
    clauseTable,
    expandModule,
  )
import Macrame.Internal.Heads (MacroHeads (..), ReadHeads (..), readHeads)
import Macrame.Internal.Lookup (localMacroName)
import Macrame.Internal.Options (Options (..), defaultOptions, parseOptions)
import Macrame.Internal.Pending (Key (..), Pending (..), forget, recall, remember)
import Macrame.Internal.Report (addToParsed, addToRenamed)
import Macrame.Internal.Resolve
  ( Resolved (..),
    Segment (..),
    Split (..),
    compareWith,
    groupSegment,
    resolveAll,
    segmentOf,
    segments,
    uniqueNames,
  )
import Macrame.Internal.Scan (Owned (..), scan)
import Macrame.Internal.Signature
  ( Macros (..),
    Reading (..),
    ReadyMacro (..),
    SuspendedMacro (..),
    readModule,
  )
import Macrame.Internal.Suspend (clauseEdges, closure, heldUses)
import Macrame.Internal.Tags (TagContext (..), TagTable (..), newTagTable, tagContext)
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
-- and expand the uses. On any error, the module stays as it is and GHC
-- stops after parsing. Otherwise the clauses are swapped for stubs, the
-- uses for what they expand to, and the names the plugin resolved are
-- kept for the renamer hook. With dump-expansions, the expanded module
-- is printed.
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
      table <- readIORef ref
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
            heldUseSpans = held,
            resolved = reverse table.resolved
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
            | Just p <- [parts]
            ]
      resolved = case reading of
        Nothing -> []
        Just r ->
          uniqueNames
            ( r.resolved
                ++ maybe [] (.resolved) parts
                ++ if opts.resolveAll
                  then resolveAll r.scopes split.splices collection.groups events
                  else []
            )
      -- Expansion runs only on a module with no error so far. Its own
      -- errors stop the module too.
      rewritten
        | any isError checkDiagnostics = Nothing
        | otherwise = Just (expandModule expansionEnv uses collection.decls)
      ds = checkDiagnostics ++ maybe [] (.diagnostics) rewritten
      expanded = m {hsmodDecls = maybe collection.decls (.decls) rewritten}
      changed = hpm {hpm_module = L l expanded}
      expansionEnv =
        ExpandEnv
          { table = maybe Map.empty (clauseTable ms.ms_mod . (.bodies.macros)) parts,
            binders = bindingSpans events
          }
      uses = maybe [] (.checked.uses) parts
  if any isError ds
    then do
      liftIO (forget key)
      pure (addToParsed diagOpts opts ds result)
    else do
      liftIO $
        if null resolved
          then forget key
          else
            remember
              key
              Pending {file, splices = split.splices, resolved, compared = Nothing}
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
    file = srcSpanFileName_maybe (moduleStart ms result)
    signed g = isJust g.signature
    names = Set.fromList . map (.name)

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

-- | The heads, bodies and uses of a module, read and checked.
data Parts = Parts
  { heads :: ReadHeads,
    bodies :: ReadBodies,
    used :: ReadUses,
    checked :: CheckedUses,
    -- | Every suspended macro, after spreading.
    suspended :: Set OccName,
    -- | The outermost uses that involve a suspended macro.
    heldUseSpans :: [SrcSpan],
    -- | Every tag resolved, to compare with GHC.
    resolved :: [Resolved]
  }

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

-- | Compare the names of this group's segment with GHC. See
-- Note [Checking with GHC] in "Macrame.Internal.Resolve".
renamed ::
  [CommandLineOption] -> TcGblEnv -> HsGroup GhcRn -> TcM (TcGblEnv, HsGroup GhcRn)
renamed opts env group = do
  let key = keyOfEnv env
  pending <- liftIO (recall key)
  case pending of
    Just p | not (null p.resolved) -> do
      let k = case p.file >>= \f -> groupSegment f p.splices group of
            Just found -> found
            -- An empty group: see Note [Checking with GHC].
            Nothing -> maybe (Segment 1) (\(Segment n) -> Segment (n + 1)) p.compared
          (now, later) = partition (\r -> r.segment == k) p.resolved
      liftIO (remember key p {resolved = later, compared = Just k})
      check opts env now
    _ -> pure ()
  pure (env, group)

-- | Compare the names whose segment never got a group, and drop the
-- module's state.
typechecked :: [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
typechecked opts _ env = do
  let key = keyOfEnv env
  pending <- liftIO (recall key)
  liftIO (forget key)
  mapM_ (check opts env . (.resolved)) pending
  pure env

-- | Compare names with GHC's environment and report the differences.
check :: [CommandLineOption] -> TcGblEnv -> [Resolved] -> TcM ()
check opts env rs = do
  dflags <- getDynFlags
  addToRenamed
    (initDiagOpts dflags)
    -- Bad options were reported when parsing, and then nothing is
    -- pending: this never falls back.
    (fromRight defaultOptions (parseOptions opts))
    (mapMaybe (compareWith (moduleName env.tcg_mod) env.tcg_rdr_env) rs)
