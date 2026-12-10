{-# LANGUAGE CPP #-}

-- | Differences between the supported GHC versions.
--
-- See Note [Why Compat].
module Macrame.Internal.Compat
  ( -- * Plugins
    mkStaticPlugin,

    -- * Syntax
    matchPats,
    rhsList,
    mkStubBind,
    quasiQuoter,
    itemHead,

    -- * Home units
    lookupHomeModule,
  )
where

import GHC.Hs
  ( GRHSs (..),
    GhcPs,
    HsBind,
    HsUntypedSplice (..),
    LGRHS,
    LHsExpr,
    LPat,
    Match (..),
  )
import GHC.Hs.Utils (mkFunBind, mkPrefixFunRhs, mkSimpleMatch)
import GHC.Plugins
  ( CommandLineOption,
    HscEnv,
    Module,
    Plugin,
    PluginWithArgs (..),
    StaticPlugin (..),
    hsc_HUG,
  )
#if MIN_VERSION_ghc(9,14,0)
import Data.List.NonEmpty qualified as NonEmpty
#endif
#if MIN_VERSION_ghc(9,12,0)
import GHC.Parser.Annotation (noAnn, noLocA)
import GHC.Plugins (unLoc)
#endif
#if !MIN_VERSION_ghc(9,14,0)
import GHC.Parser.Annotation (locA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan (..),
    mkSrcLoc,
    mkSrcSpan,
    srcSpanFile,
    srcSpanStartCol,
    srcSpanStartLine,
  )
import GHC.Unit.Module (moduleNameString)
#endif
import GHC.Hs (IEWrappedName (..))
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Basic (Origin (..))
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Unit.Home.ModInfo (HomeModInfo)
#if MIN_VERSION_ghc(9,14,0)
import GHC.Unit.Home.Graph qualified as Graph
#else
import GHC.Unit.Env qualified as Graph
#endif

{- Note [Why Compat]

The GHC API changes between the supported versions (9.10 to 9.14).
All the CPP for that lives here, so the rest of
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

Real users (-fplugin=Macrame) get it once. The plugin does nothing
before parsing anyway.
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

-- | The right-hand sides of a clause. A NonEmpty from 9.14.
rhsList :: GRHSs GhcPs body -> [LGRHS GhcPs body]
#if MIN_VERSION_ghc(9,14,0)
rhsList g = NonEmpty.toList (grhssGRHSs g)
#else
rhsList = grhssGRHSs
#endif

-- | @name = body@, a binding with no patterns, as if the user wrote it.
mkStubBind :: LocatedN RdrName -> LHsExpr GhcPs -> HsBind GhcPs
#if MIN_VERSION_ghc(9,12,0)
mkStubBind n body =
  mkFunBind FromSource n [mkSimpleMatch (mkPrefixFunRhs n noAnn) (noLocA []) body]
#else
mkStubBind n body =
  mkFunBind FromSource n [mkSimpleMatch (mkPrefixFunRhs n) [] body]
#endif

-- | The quoter of a quasi-quote @[q| ... |]@, with its location.
--
-- Before 9.14 the parser keeps no location for the quoter, only for
-- the quoted text, which starts right after @[q|@. The quoter's span is
-- worked out from there: @[q|@ is always written with no spaces.
quasiQuoter :: HsUntypedSplice GhcPs -> Maybe (LocatedN RdrName)
#if MIN_VERSION_ghc(9,14,0)
quasiQuoter s = case s of
  HsQuasiQuote _ q _ -> Just q
  _ -> Nothing
#else
quasiQuoter s = case s of
  HsQuasiQuote _ q (L l _) -> case locA l of
    RealSrcSpan r _ ->
      let f = srcSpanFile r
          line = srcSpanStartLine r
          end = srcSpanStartCol r - 1
          start = end - length (written q)
          quoter = mkSrcSpan (mkSrcLoc f line start) (mkSrcLoc f line end)
       in Just (L (noAnnSrcSpan quoter) q)
    UnhelpfulSpan _ -> Nothing
  _ -> Nothing
  where
    written q = case q of
      Qual m o -> moduleNameString m ++ "." ++ occNameString o
      _ -> occNameString (rdrNameOcc q)
#endif

-- | The name of an import item (@x@, @pattern P@, @type T@, ...).
-- Nothing for @default C@ (9.12+), which names no entity.
itemHead :: IEWrappedName GhcPs -> Maybe (LocatedN RdrName)
itemHead w = case w of
  IEName _ n -> Just n
  IEPattern _ n -> Just n
  IEType _ n -> Just n
#if MIN_VERSION_ghc(9,12,0)
  IEDefault _ _ -> Nothing
#endif
#if MIN_VERSION_ghc(9,14,0)
  IEData _ n -> Just n
#endif

-- | A module of the home units, if it was compiled in this session.
-- Pure before 9.14, in IO from 9.14.
lookupHomeModule :: HscEnv -> Module -> IO (Maybe HomeModInfo)
#if MIN_VERSION_ghc(9,14,0)
lookupHomeModule env m = Graph.lookupHugByModule m (hsc_HUG env)
#else
lookupHomeModule env m = pure (Graph.lookupHugByModule m (hsc_HUG env))
#endif
