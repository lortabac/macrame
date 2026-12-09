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
import GHC.Hs (GhcRn, HsGroup, HsParsedModule (..))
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
  ( SrcSpan (..),
    getLoc,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    srcSpanFile,
  )
import Macrame.Internal.Diagnostic (BadPluginOption (..), Diagnostic (..))
import Macrame.Internal.Options (defaultOptions, parseOptions)
import Macrame.Internal.Report (addToParsed)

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
      Right _ -> pure result
  where
    start = moduleStart ms result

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
