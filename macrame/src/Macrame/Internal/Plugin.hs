-- | The plugin record. Each hook handles one stage of compiling a
-- module, in the order GHC calls them: driver, parsed, renamed,
-- typechecked.
module Macrame.Internal.Plugin
  ( -- * Plugin
    plugin,
  )
where

import Data.List.NonEmpty qualified as NonEmpty
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Diagnostic (initDiagOpts)
import GHC.Hs (GhcRn, HsGroup, HsModule (..), HsParsedModule (..))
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
    ml_hs_file,
  )
import GHC.Tc.Types (TcGblEnv, TcM)
import GHC.Types.Error (isEmptyMessages)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan (..),
    getLoc,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    srcSpanFile,
  )
import GHC.Utils.Error (DiagOpts)
import Macrame.Internal.Clause (Collection (..), Group (..), Status (..), collect)
import Macrame.Internal.Diagnostic
  ( BadPluginOption (..),
    Diagnostic (..),
    Level (..),
    level,
  )
import Macrame.Internal.Options (Options, defaultOptions, parseOptions)
import Macrame.Internal.Report (addToParsed)
import Macrame.Internal.Scan (Owned (..), scan)
import Macrame.Internal.Walk (walk)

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
parsed :: [CommandLineOption] -> ModSummary -> ParsedResult -> Hsc ParsedResult
parsed opts ms result
  | not (isEmptyMessages result.parsedResultMessages.psErrors) = pure result
  | otherwise = case parseOptions opts of
      Left es ->
        pure $
          addToParsed
            (initDiagOpts ms.ms_hspp_opts)
            defaultOptions
            [BadPluginOption (MkBadPluginOption start e) | e <- NonEmpty.toList es]
            result
      Right o -> pure (macros (initDiagOpts ms.ms_hspp_opts) o result)
  where
    start = moduleStart ms result

-- | Collect the macro clauses and check the module. On any error, the
-- module stays as it is and GHC stops after parsing. Otherwise the
-- clauses are swapped for stubs.
macros :: DiagOpts -> Options -> ParsedResult -> ParsedResult
macros diagOpts opts result
  | any isError ds = addToParsed diagOpts opts ds result
  | otherwise = addToParsed diagOpts opts ds result {parsedResultModule = changed}
  where
    hpm = result.parsedResultModule
    L l m = hpm.hpm_module
    collection = collect m.hsmodDecls
    ds =
      concat [NonEmpty.toList ps | Group {status = Broken ps} <- collection.groups]
        ++ collection.stray
        ++ map (.diagnostic) (scan (walk m))
    changed = hpm {hpm_module = L l m {hsmodDecls = collection.decls}}
    isError d = case level d of
      Error -> True
      Warning _ -> False

-- | Line 1, column 1 of the module's file, where problems with the
-- whole module are reported. The file name is the one the user wrote,
-- also under CPP.
moduleStart :: ModSummary -> ParsedResult -> SrcSpan
moduleStart ms result = case getLoc result.parsedResultModule.hpm_module of
  RealSrcSpan s _ -> start (srcSpanFile s)
  UnhelpfulSpan _ -> maybe noSrcSpan (start . fsLit) (ml_hs_file ms.ms_location)
  where
    start f = mkSrcSpan (mkSrcLoc f 1 1) (mkSrcLoc f 1 1)

-- | Tell GHC which names were used.
renamed ::
  [CommandLineOption] -> TcGblEnv -> HsGroup GhcRn -> TcM (TcGblEnv, HsGroup GhcRn)
renamed _ env group = pure (env, group)

-- | Store the module's macro table.
typechecked :: [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
typechecked _ _ env = pure env
