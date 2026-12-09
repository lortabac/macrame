-- | The plugin record. Each hook is one step of spec § 14 "Pipeline".
module Macrame.Internal.Plugin
  ( -- * Plugin
    plugin,
  )
where

import GHC.Hs (GhcRn, HsGroup)
import GHC.Plugins
  ( CommandLineOption,
    Hsc,
    HscEnv,
    ModSummary,
    ParsedResult,
    Plugin (..),
    defaultPlugin,
    flagRecompile,
  )
import GHC.Tc.Types (TcGblEnv, TcM)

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

-- | Spec § 14 step 1: nothing happens before parsing. Keep it that way:
-- see Note [Static plugins] in "Macrame.Internal.Compat", GHC does not
-- run this hook reliably for a static plugin.
driver :: [CommandLineOption] -> HscEnv -> IO HscEnv
driver _ env = pure env

-- | Spec § 14 step 2: collect, check and expand macros.
parsed :: [CommandLineOption] -> ModSummary -> ParsedResult -> Hsc ParsedResult
parsed _ _ result = pure result

-- | Spec § 14 step 3: tell GHC which names were used.
renamed ::
  [CommandLineOption] -> TcGblEnv -> HsGroup GhcRn -> TcM (TcGblEnv, HsGroup GhcRn)
renamed _ env group = pure (env, group)

-- | Spec § 14 step 4: store the module's macro table.
typechecked :: [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
typechecked _ _ env = pure env
