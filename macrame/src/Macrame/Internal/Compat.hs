{-# LANGUAGE CPP #-}

-- | Differences between the supported GHC versions.
--
-- See Note [Why Compat].
module Macrame.Internal.Compat
  ( -- * Plugins
    mkStaticPlugin,

    -- * Syntax
    matchPats,

    -- * Home units
    lookupHomeModule,
  )
where

import GHC.Hs (GhcPs, LPat, Match (..))
import GHC.Plugins
  ( CommandLineOption,
    HscEnv,
    Module,
    Plugin,
    PluginWithArgs (..),
    StaticPlugin (..),
    hsc_HUG,
  )
#if MIN_VERSION_ghc(9,12,0)
import GHC.Plugins (unLoc)
#endif
import GHC.Unit.Home.ModInfo (HomeModInfo)
#if MIN_VERSION_ghc(9,14,0)
import GHC.Unit.Home.Graph qualified as Graph
#else
import GHC.Unit.Env qualified as Graph
#endif

{- Note [Why Compat]

The GHC API changes between the supported versions (spec § 14
"Supported compilers"). All the CPP for that lives here, so the rest of
the code is the same on every version. Some exports are not used yet;
they are here so every GHC compiles them.
-}

{- Note [Static plugins]

The test runner adds the plugin to the session through hsc_plugins,
not with -fplugin. What GHC does with driverPlugin for a static plugin
depends on the version, so no code may rely on it:

- 9.10: initializePlugins only redoes the work when the -fplugin list
  changes ("FIXME: we should check static plugins too" in its source),
  so in a session with only static plugins the hook never runs.
- 9.12+: spInitialised is set on the copy of the environment being
  initialised, so the hook may run once per module.

Real users (-fplugin=Macrame) get it once. Spec § 14 step 1 wants
nothing there anyway.
-}

-- | A static plugin with its options. See Note [Static plugins].
mkStaticPlugin :: Plugin -> [CommandLineOption] -> StaticPlugin
#if MIN_VERSION_ghc(9,12,0)
mkStaticPlugin p args =
  StaticPlugin {spPlugin = PluginWithArgs p args, spInitialised = False}
#else
mkStaticPlugin p args = StaticPlugin {spPlugin = PluginWithArgs p args}
#endif

-- | The patterns of a clause. From 9.12 they carry a location.
matchPats :: Match GhcPs body -> [LPat GhcPs]
#if MIN_VERSION_ghc(9,12,0)
matchPats m = unLoc (m_pats m)
#else
matchPats = m_pats
#endif

-- | A module of the home units, if it was compiled in this session.
-- Pure before 9.14, in IO from 9.14.
lookupHomeModule :: HscEnv -> Module -> IO (Maybe HomeModInfo)
#if MIN_VERSION_ghc(9,14,0)
lookupHomeModule env m = Graph.lookupHugByModule m (hsc_HUG env)
#else
lookupHomeModule env m = pure (Graph.lookupHugByModule m (hsc_HUG env))
#endif
