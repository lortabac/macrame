{-# LANGUAGE CPP #-}
{-# LANGUAGE MonoLocalBinds #-}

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
    stringLiteral,
    ConArgs (..),
    conPatArgs,

    -- * Loops
    bindsList,
    bindsFromList,
    simpleMatch,
    withMatchPats,
    withConPat,

    -- * Types
    ConFields (..),
    ConField (..),
    RecordField (..),
    h98Fields,
    plainArrow,
    bangMarked,
    binderName,

    -- * Spreads
    PrefixField,
    RecordFieldDecl,
    FieldForm (..),
    fieldForm,
    recordFieldForm,
    recordFieldLabels,
    withFieldType,
    withRecordField,
    newRecordField,
    setFirstName,
    prefixConFrom,
    recordConFrom,
    prefixFields,
    h98PrefixFields,
    h98RecordFields,
    gadtRecordFields,
    prefixPatArgs,

    -- * Hygiene
    SpecialiseParts (..),
    specialiseParts,

    -- * Names
    childrenNamed,
    localVar,

    -- * Home units
    lookupHomeModule,

    -- * Files and interfaces
    isHomeModule,
    moduleLocation,
    ifaceHash,
    sourceHash,
    graphSourceHash,
  )
where

import Data.Data (Data, gmapM, gmapQ)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Core.DataCon (HsSrcBang (..))
import GHC.Data.FastString (FastString)
import GHC.Hs
  ( ConDecl (..),
    FieldOcc (..),
    GRHSs (..),
    GhcPs,
    HsBind,
    HsConDeclGADTDetails (..),
    HsConDeclH98Details,
    HsConDetails (..),
    HsConPatDetails,
    HsLit (..),
    HsTyVarBndr (..),
    HsType (..),
    HsUntypedSplice (..),
    LGRHS,
    LHsBind,
    LHsBinds,
    LHsExpr,
    LHsTyVarBndr,
    LHsType,
    LMatch,
    LPat,
    Match (..),
    Pat (..),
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
import GHC.Types.GREInfo (GREInfo)
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.SourceText (SourceText)
import GHC.Types.SrcLoc (GenLocated (..), unLoc)
import GHC.Utils.Monad.State.Strict (State, evalState, state)
import Language.Haskell.Syntax.Extension (noExtField)
#if MIN_VERSION_ghc(9,14,0)
import GHC.Types.Name.Reader
  ( GlobalRdrElt,
    GlobalRdrEltX (..),
    LookupGRE (..),
    ParentGRE (..),
  )
#else
import GHC.Types.Name.Reader (GlobalRdrElt, LookupChild (..), LookupGRE (..), greName)
#endif
#if MIN_VERSION_ghc(9,14,0)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Hs (Sig (..))
#else
import GHC.Hs (Sig)
#endif
#if MIN_VERSION_ghc(9,12,0)
import GHC.Hs (HsBndrVar (..))
#endif
import GHC.Parser.Annotation (noAnn, noLocA)
#if MIN_VERSION_ghc(9,14,0)
import GHC.Hs
  ( HsConDeclField (..),
    HsConDeclRecField (..),
    HsMultAnnOf (..),
    LHsConDeclRecField,
  )
import Language.Haskell.Syntax.Basic (SrcStrictness (..), SrcUnpackedness (..))
#else
import GHC.Hs (ConDeclField (..), HsScaled (..), LBangType, LConDeclField)
#endif
#if MIN_VERSION_ghc(9,12,0) && !MIN_VERSION_ghc(9,14,0)
import GHC.Hs (HsArrowOf (..))
import Language.Haskell.Syntax.Basic
  ( HsBang (..),
    SrcStrictness (..),
    SrcUnpackedness (..),
  )
#endif
#if !MIN_VERSION_ghc(9,12,0)
import GHC.Data.Bag (bagToList, listToBag)
import GHC.Hs (HsArrow (..))
import Language.Haskell.Syntax.Basic (SrcStrictness (..), SrcUnpackedness (..))
#endif
#if !MIN_VERSION_ghc(9,14,0)
import GHC.Parser.Annotation (locA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name.Reader (rdrNameOcc)
import GHC.Types.SrcLoc
  ( SrcSpan (..),
    mkSrcLoc,
    mkSrcSpan,
    srcSpanFile,
    srcSpanStartCol,
    srcSpanStartLine,
  )
import GHC.Unit.Module (moduleNameString)
#endif
import GHC.Fingerprint (Fingerprint)
import GHC.Hs (GhcRn, HsExpr (HsVar), IEWrappedName (..))
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Basic (Origin (..))
import GHC.Types.Name (Name, isInternalName)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Unit.Finder (findExactModule)
import GHC.Unit.Finder.Types (InstalledFindResult (..))
import GHC.Unit.Home.ModInfo (HomeModInfo)
import GHC.Unit.Module.Location (ModLocation)
import GHC.Unit.Module.ModIface (ModIface, mi_iface_hash, mi_src_hash)
import GHC.Unit.Types (moduleUnit, toUnitId)
#if MIN_VERSION_ghc(9,14,0)
import GHC.Types.Name.Reader (WithUserRdr (..))
-- Before 9.14, the block above imports SrcSpan (..).
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Driver.Env (hsc_mod_graph)
import GHC.Unit.Home.Graph qualified as Graph
import GHC.Unit.Module.Graph
  ( ModuleNodeInfo (..),
    mgLookupModule,
    moduleNodeInfoLocation,
  )
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Unit.Types (IsBootInterface (..))
#else
import GHC.Driver.Config.Finder (initFinderOpts)
import GHC.Driver.Env (HscEnv (..), hsc_home_unit_maybe, hsc_units)
import GHC.Unit.Env (homeUnitEnv_dflags)
import GHC.Unit.Env qualified as Graph
import GHC.Unit.Module.Graph (mgLookupModule)
import GHC.Unit.Module.ModIface (mi_final_exts)
import GHC.Unit.Module.ModSummary (ModSummary (..))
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

-- | A string literal: its source text and its value. From 9.12 a
-- multiline string is one too.
stringLiteral :: HsLit GhcPs -> Maybe (SourceText, FastString)
#if MIN_VERSION_ghc(9,12,0)
stringLiteral l = case l of
  HsString st s -> Just (st, s)
  HsMultilineString st s -> Just (st, s)
  _ -> Nothing
#else
stringLiteral l = case l of
  HsString st s -> Just (st, s)
  _ -> Nothing
#endif

-- | The arguments of a constructor pattern.
data ConArgs
  = PrefixArgs [LPat GhcPs]
  | InfixArgs (LPat GhcPs) (LPat GhcPs)
  | -- | @C {..}@, in any form.
    RecordArgs
  | -- | Some type argument, as in @C \@t x@.
    TypeArgs

-- | The arguments of a constructor pattern. Before 9.14 type arguments
-- are a list apart; from 9.14 they are 'InvisPat's among the others.
conPatArgs :: HsConPatDetails GhcPs -> ConArgs
#if MIN_VERSION_ghc(9,14,0)
conPatArgs d = case d of
  PrefixCon ps
    | any (isInvis . unLoc) ps -> TypeArgs
    | otherwise -> PrefixArgs ps
  InfixCon a b -> InfixArgs a b
  RecCon _ -> RecordArgs
  where
    isInvis p = case p of
      InvisPat {} -> True
      _ -> False
#else
conPatArgs d = case d of
  PrefixCon [] ps -> PrefixArgs ps
  PrefixCon _ _ -> TypeArgs
  InfixCon a b -> InfixArgs a b
  RecCon _ -> RecordArgs
#endif

-- | The bindings of a group, in order. A 'GHC.Data.Bag.Bag' before 9.12.
bindsList :: LHsBinds GhcPs -> [LHsBind GhcPs]
#if MIN_VERSION_ghc(9,12,0)
bindsList = id
#else
bindsList = bagToList
#endif

-- | Bindings as a group.
bindsFromList :: [LHsBind GhcPs] -> LHsBinds GhcPs
#if MIN_VERSION_ghc(9,12,0)
bindsFromList = id
#else
bindsFromList = listToBag
#endif

-- | @p -> body@, in the context and at the place of the match given.
simpleMatch ::
  LMatch GhcPs (LHsExpr GhcPs) ->
  LPat GhcPs ->
  LHsExpr GhcPs ->
  LMatch GhcPs (LHsExpr GhcPs)
#if MIN_VERSION_ghc(9,12,0)
simpleMatch (L l m) p body = L l (unLoc (mkSimpleMatch m.m_ctxt (noLocA [p]) body))
#else
simpleMatch (L l m) p body = L l (unLoc (mkSimpleMatch m.m_ctxt [p] body))
#endif

-- | A match with other patterns.
withMatchPats :: [LPat GhcPs] -> Match GhcPs body -> Match GhcPs body
#if MIN_VERSION_ghc(9,12,0)
withMatchPats ps m = case m.m_pats of
  L l _ -> m {m_pats = L l ps}
#else
withMatchPats ps m = m {m_pats = ps}
#endif

-- | A constructor pattern with another constructor and other
-- arguments, all positional. Any other pattern stays.
withConPat :: LocatedN RdrName -> [LPat GhcPs] -> Pat GhcPs -> Pat GhcPs
withConPat c ps p = case p of
  ConPat x _ _ -> ConPat x c prefix
  _ -> p
  where
#if MIN_VERSION_ghc(9,14,0)
    prefix = PrefixCon ps
#else
    prefix = PrefixCon [] ps
#endif

-- | A module of the home units, if it was compiled in this session.
-- Pure before 9.14, in IO from 9.14.
lookupHomeModule :: HscEnv -> Module -> IO (Maybe HomeModInfo)
#if MIN_VERSION_ghc(9,14,0)
lookupHomeModule env m = Graph.lookupHugByModule m (hsc_HUG env)
#else
lookupHomeModule env m = pure (Graph.lookupHugByModule m (hsc_HUG env))
#endif

-- | Whether a module is of a home unit: compiled in this build.
isHomeModule :: HscEnv -> Module -> Bool
#if MIN_VERSION_ghc(9,14,0)
isHomeModule env m = Graph.memberHugUnit (moduleUnit m) (hsc_HUG env)
#else
isHomeModule env m = Graph.unitEnv_member (toUnitId (moduleUnit m)) (hsc_HUG env)
#endif

-- | Where a module's source and interface files are. A module of this
-- build is in the module graph, when there is one (not in one-shot
-- mode). Else the finder looks for it, as GHC does for an interface
-- file: by identity, so a module hidden from imports is found too.
moduleLocation :: HscEnv -> Module -> IO (Maybe ModLocation)
#if MIN_VERSION_ghc(9,14,0)
moduleLocation env m = case mgLookupModule (hsc_mod_graph env) m of
  Just n -> pure (Just (moduleNodeInfoLocation n))
  Nothing -> do
    r <- findExactModule env (toUnitId <$> m) NotBoot
    pure $ case r of
      InstalledFound loc -> Just loc
      _ -> Nothing
#else
moduleLocation env m = case mgLookupModule (hsc_mod_graph env) m of
  Just ms -> pure (Just (ms_location ms))
  Nothing -> do
    r <-
      findExactModule
        (hsc_FC env)
        (initFinderOpts (hsc_dflags env))
        (initFinderOpts . homeUnitEnv_dflags <$> hsc_HUG env)
        (hsc_units env)
        (hsc_home_unit_maybe env)
        (toUnitId <$> m)
    pure $ case r of
      InstalledFound loc _ -> Just loc
      _ -> Nothing
#endif

-- | The hash of a whole interface. It changes with anything in it,
-- annotations included.
ifaceHash :: ModIface -> Fingerprint
#if MIN_VERSION_ghc(9,14,0)
ifaceHash = mi_iface_hash
#else
ifaceHash iface = mi_iface_hash (mi_final_exts iface)
#endif

-- | The hash of the module's source file, as its interface records it.
-- From 9.14 an interface may have none: -fno-write-if-self-recomp
-- leaves it out.
sourceHash :: ModIface -> Maybe Fingerprint
#if MIN_VERSION_ghc(9,14,0)
sourceHash = mi_src_hash
#else
sourceHash = Just . mi_src_hash
#endif

-- | The hash of a module's source, from the module graph: for a module
-- compiled in this session, not in one-shot mode. The fallback when the
-- interface has none.
graphSourceHash :: HscEnv -> Module -> Maybe Fingerprint
#if MIN_VERSION_ghc(9,14,0)
graphSourceHash env m = case mgLookupModule (hsc_mod_graph env) m of
  Just (ModuleNodeCompile ms) -> Just (ms_hs_hash ms)
  _ -> Nothing
#else
graphSourceHash env m = ms_hs_hash <$> mgLookupModule (hsc_mod_graph env) m
#endif

-- | The fields of a constructor in Haskell 98 syntax.
data ConFields
  = Positional [ConField]
  | Infix ConField ConField
  | -- | Record syntax with at least one field.
    RecordFields [RecordField]

-- | A field of a constructor: its type, and whether it has a
-- strictness mark (@!@ or @~@). An UNPACK pragma alone is no mark.
data ConField = ConField {marked :: Bool, ty :: LHsType GhcPs}

-- | One field declaration of a record, with all the labels declared
-- together, as @width, height :: Double@.
data RecordField = RecordField {labels :: [LocatedN RdrName], field :: ConField}

-- | The fields of a constructor in Haskell 98 syntax. Before 9.14 a
-- strictness mark is a node around the field's type. An empty record
-- @C {}@ counts as positional: Core can't tell it apart.
--
-- A label is the first name inside its field occurrence, whose shape
-- differs between versions.
h98Fields :: HsConDeclH98Details GhcPs -> ConFields
#if MIN_VERSION_ghc(9,14,0)
h98Fields d = case d of
  PrefixCon fs -> Positional (map field fs)
  InfixCon a b -> Infix (field a) (field b)
  RecCon (L _ []) -> Positional []
  RecCon (L _ fs) -> RecordFields (map (record . unLoc) fs)
  where
    field f = ConField {marked = strict f.cdf_bang, ty = f.cdf_type}
    -- The extension constructor can't happen in parsed syntax: GHC
    -- knows it, so it needs no case.
    record :: HsConDeclRecField GhcPs -> RecordField
    record (HsConDeclRecField _ ns spec) =
      RecordField {labels = concatMap firstName ns, field = field spec}
#else
h98Fields d = case d of
  PrefixCon _ fs -> Positional (map (field . scaled) fs)
  InfixCon a b -> Infix (field (scaled a)) (field (scaled b))
  RecCon (L _ []) -> Positional []
  RecCon (L _ fs) -> RecordFields (map (record . unLoc) fs)
  where
    scaled (HsScaled _ t) = t
    field t = case unLoc t of
      HsBangTy _ b inner -> ConField {marked = typeBang b, ty = inner}
      HsDocTy _ inner _ -> field inner
      _ -> ConField {marked = False, ty = t}
    record r =
      RecordField
        { labels = concatMap firstName r.cd_fld_names,
          field = field r.cd_fld_type
        }
#endif

-- | The first name inside, if any.
firstName :: (Data a) => a -> [LocatedN RdrName]
firstName x = case cast x of
  Just n -> [n]
  Nothing -> take 1 (concat (gmapQ firstName x))

#if MIN_VERSION_ghc(9,12,0) && !MIN_VERSION_ghc(9,14,0)
typeBang :: HsBang -> Bool
typeBang (HsBang _ s) = strict s
#elif !MIN_VERSION_ghc(9,14,0)
typeBang :: HsSrcBang -> Bool
typeBang = bangMarked
#endif

-- | The two sides of a plain arrow @a -> b@. Nothing for any other
-- type, a linear arrow included.
plainArrow :: HsType GhcPs -> Maybe (LHsType GhcPs, LHsType GhcPs)
#if MIN_VERSION_ghc(9,14,0)
plainArrow t = case t of
  HsFunTy _ (HsUnannotated _) a b -> Just (a, b)
  _ -> Nothing
#else
plainArrow t = case t of
  HsFunTy _ (HsUnrestrictedArrow _) a b -> Just (a, b)
  _ -> Nothing
#endif

-- | Whether a bang has a strictness mark. An UNPACK pragma alone has
-- none.
bangMarked :: HsSrcBang -> Bool
#if MIN_VERSION_ghc(9,12,0) && !MIN_VERSION_ghc(9,14,0)
bangMarked (HsSrcBang _ (HsBang _ s)) = strict s
#else
bangMarked (HsSrcBang _ _ s) = strict s
#endif

strict :: SrcStrictness -> Bool
strict s = case s of
  NoSrcStrict -> False
  _ -> True

-- | The name a type variable binder binds. Nothing for a wildcard
-- binder @_@, which exists from 9.12.
binderName :: LHsTyVarBndr flag GhcPs -> Maybe RdrName
#if MIN_VERSION_ghc(9,12,0)
binderName b = case unLoc b of
  HsTvb {tvb_var = HsBndrVar _ n} -> Just (unLoc n)
  HsTvb {tvb_var = HsBndrWildCard _} -> Nothing
#else
binderName b = case unLoc b of
  UserTyVar _ _ n -> Just (unLoc n)
  KindedTyVar _ _ n _ -> Just (unLoc n)
#endif

-- Spreads

-- | A positional field of a constructor.
#if MIN_VERSION_ghc(9,14,0)
type PrefixField = HsConDeclField GhcPs
#else
type PrefixField = HsScaled GhcPs (LBangType GhcPs)
#endif

-- | One field declaration of a record, with its labels.
#if MIN_VERSION_ghc(9,14,0)
type RecordFieldDecl = LHsConDeclRecField GhcPs
#else
type RecordFieldDecl = LConDeclField GhcPs
#endif

-- | The type of a field, plain or with a strictness mark or an UNPACK
-- pragma. A doc comment is looked through.
data FieldForm = PlainField (LHsType GhcPs) | BangField (LHsType GhcPs)

-- | The form of a positional field.
fieldForm :: PrefixField -> FieldForm
#if MIN_VERSION_ghc(9,14,0)
fieldForm f = case (f.cdf_unpack, f.cdf_bang, typeForm f.cdf_type) of
  (NoSrcUnpack, NoSrcStrict, form) -> form
  (_, _, form) -> BangField (formType form)
#else
fieldForm (HsScaled _ t) = typeForm t
#endif

-- | The form of the type of a record field.
recordFieldForm :: RecordFieldDecl -> FieldForm
#if MIN_VERSION_ghc(9,14,0)
recordFieldForm (L _ (HsConDeclRecField _ _ spec)) = fieldForm spec
#else
recordFieldForm (L _ f) = typeForm f.cd_fld_type
#endif

-- | The form of a field's type. Before 9.14 a mark is a node around the
-- type; from 9.14 it is in the field.
typeForm :: LHsType GhcPs -> FieldForm
#if MIN_VERSION_ghc(9,14,0)
typeForm t = case unLoc t of
  HsDocTy _ inner _ -> typeForm inner
  _ -> PlainField t
#else
typeForm t = case unLoc t of
  HsDocTy _ inner _ -> typeForm inner
  other -> case bangOf other of
    Just b
      | NoSrcUnpack <- b.unpack, NoSrcStrict <- b.strictness -> typeForm b.inner
      | otherwise -> BangField (formType (typeForm b.inner))
    Nothing -> PlainField t

-- | A mark around the type of a field, and the type.
data Bang = Bang
  { unpack :: SrcUnpackedness,
    strictness :: SrcStrictness,
    inner :: LHsType GhcPs
  }

-- | The mark around the type of a field.
bangOf :: HsType GhcPs -> Maybe Bang
#if MIN_VERSION_ghc(9,12,0)
bangOf t = case t of
  HsBangTy _ (HsBang u s) inner -> Just (Bang u s inner)
  _ -> Nothing
#else
bangOf t = case t of
  HsBangTy _ (HsSrcBang _ u s) inner -> Just (Bang u s inner)
  _ -> Nothing
#endif
#endif

-- | The type of a field, under any mark.
formType :: FieldForm -> LHsType GhcPs
formType f = case f of
  PlainField t -> t
  BangField t -> t

-- | The labels of a record field declaration.
recordFieldLabels :: RecordFieldDecl -> [LocatedN RdrName]
#if MIN_VERSION_ghc(9,14,0)
recordFieldLabels (L _ (HsConDeclRecField _ ns _)) = concatMap firstName ns
#else
recordFieldLabels (L _ f) = concatMap firstName f.cd_fld_names
#endif

-- | A positional field with another type, and no doc.
withFieldType :: LHsType GhcPs -> PrefixField -> PrefixField
#if MIN_VERSION_ghc(9,14,0)
withFieldType t f = f {cdf_type = t, cdf_doc = Nothing}
#else
withFieldType t (HsScaled m _) = HsScaled m t
#endif

-- | A record field with one label, another type, and no doc. The other
-- labels are dropped.
withRecordField ::
  LocatedN RdrName -> LHsType GhcPs -> RecordFieldDecl -> RecordFieldDecl
#if MIN_VERSION_ghc(9,14,0)
withRecordField n t (L l (HsConDeclRecField x ns spec)) =
  L l (HsConDeclRecField x (map (setFirstName n) (take 1 ns)) (withFieldType t spec))
#else
withRecordField n t (L l f) =
  L
    l
    f
      { cd_fld_names = map (setFirstName n) (take 1 f.cd_fld_names),
        cd_fld_type = t,
        cd_fld_doc = Nothing
      }
#endif

-- | A new record field with one label. From 9.14 a record field holds
-- a positional field: the one given, with the type changed.
newRecordField :: PrefixField -> LocatedN RdrName -> LHsType GhcPs -> RecordFieldDecl
#if MIN_VERSION_ghc(9,14,0)
newRecordField f n t =
  noLocA (HsConDeclRecField noExtField [label] (withFieldType t f))
  where
    label = noLocA (FieldOcc noExtField n)
#else
newRecordField _ n t =
  noLocA (ConDeclField noAnn [noLocA (FieldOcc noExtField n)] t Nothing)
#endif

-- | The first name inside replaced.
setFirstName :: forall a. (Data a) => LocatedN RdrName -> a -> a
setFirstName n x = evalState (go x) True
  where
    go :: forall b. (Data b) => b -> State Bool b
    go y
      | Just Refl <- eqT @b @(LocatedN RdrName) =
          state (\first -> (if first then n else y, False))
      | otherwise = gmapM go y

-- | The positional fields of an H98 constructor in prefix form.
prefixFields :: HsConDeclH98Details GhcPs -> Maybe [PrefixField]
#if MIN_VERSION_ghc(9,14,0)
prefixFields d = case d of
  PrefixCon fs -> Just fs
  _ -> Nothing
#else
prefixFields d = case d of
  PrefixCon _ fs -> Just fs
  _ -> Nothing
#endif

-- | Change the positional fields of an H98 constructor in prefix form.
h98PrefixFields ::
  (Applicative f) =>
  ([PrefixField] -> f [PrefixField]) ->
  HsConDeclH98Details GhcPs ->
  Maybe (f (HsConDeclH98Details GhcPs))
#if MIN_VERSION_ghc(9,14,0)
h98PrefixFields k d = case d of
  PrefixCon fs -> Just (PrefixCon <$> k fs)
  _ -> Nothing
#else
h98PrefixFields k d = case d of
  PrefixCon ts fs -> Just (PrefixCon ts <$> k fs)
  _ -> Nothing
#endif

-- | Change the record fields of an H98 constructor.
h98RecordFields ::
  (Applicative f) =>
  ([RecordFieldDecl] -> f [RecordFieldDecl]) ->
  HsConDeclH98Details GhcPs ->
  Maybe (f (HsConDeclH98Details GhcPs))
h98RecordFields k d = case d of
  RecCon (L l fs) -> Just (RecCon . L l <$> k fs)
  _ -> Nothing

-- | Change the record fields of a GADT constructor.
gadtRecordFields ::
  (Applicative f) =>
  ([RecordFieldDecl] -> f [RecordFieldDecl]) ->
  HsConDeclGADTDetails GhcPs ->
  Maybe (f (HsConDeclGADTDetails GhcPs))
gadtRecordFields k d = case d of
  RecConGADT x (L l fs) -> Just (RecConGADT x . L l <$> k fs)
  _ -> Nothing

-- | Change the arguments of a constructor pattern in prefix form;
-- Nothing for other forms. Before 9.14 type arguments are a list apart,
-- which stays. From 9.14 they are among the arguments, so the function
-- gets them too.
prefixPatArgs ::
  (Applicative f) =>
  ([LPat GhcPs] -> f [LPat GhcPs]) ->
  HsConPatDetails GhcPs ->
  Maybe (f (HsConPatDetails GhcPs))
#if MIN_VERSION_ghc(9,14,0)
prefixPatArgs k d = case d of
  PrefixCon ps -> Just (PrefixCon <$> k ps)
  _ -> Nothing
#else
prefixPatArgs k d = case d of
  PrefixCon ts ps -> Just (PrefixCon ts <$> k ps)
  _ -> Nothing
#endif

-- | A copy of an H98 constructor, with no doc.
prefixConFrom :: LocatedN RdrName -> [PrefixField] -> ConDecl GhcPs -> ConDecl GhcPs
prefixConFrom n fs c = case c of
  ConDeclH98 {} -> c {con_name = n, con_args = prefixCon fs, con_doc = Nothing}
  _ -> c

-- | The details of an H98 constructor with positional fields.
prefixCon :: [PrefixField] -> HsConDeclH98Details GhcPs
#if MIN_VERSION_ghc(9,14,0)
prefixCon = PrefixCon
#else
prefixCon = PrefixCon []
#endif

-- | A copy of an H98 constructor in record syntax, with no doc. With no
-- field it is @C {}@.
recordConFrom :: LocatedN RdrName -> [RecordFieldDecl] -> ConDecl GhcPs -> ConDecl GhcPs
recordConFrom n fs c = case c of
  ConDeclH98 {} -> c {con_name = n, con_args = RecCon (noLocA fs), con_doc = Nothing}
  _ -> c

-- Hygiene

-- | A @SPECIALISE@ pragma with an expression, as 9.14 parses it.
data SpecialiseParts
  = forall b.
  (Data b) =>
  SpecialiseParts
  { -- | The rule binders.
    binders :: b,
    expr :: LHsExpr GhcPs,
    -- | The pragma with other binders and expression.
    rebuild :: b -> LHsExpr GhcPs -> Sig GhcPs
  }

-- | The parts of a @SPECIALISE@ pragma with an expression. Nothing for
-- any other signature, and always before 9.14.
specialiseParts :: Sig GhcPs -> Maybe SpecialiseParts
#if MIN_VERSION_ghc(9,14,0)
specialiseParts s = case s of
  SpecSigE x bs e p ->
    Just
      SpecialiseParts {binders = bs, expr = e, rebuild = \bs' e' -> SpecSigE x bs' e' p}
  _ -> Nothing
#else
specialiseParts _ = Nothing
#endif

-- | Look up the children of a parent (a class's methods and associated
-- types) by name, as GHC looks up the binders of an instance.
childrenNamed :: GlobalRdrElt -> OccName -> LookupGRE GREInfo
#if MIN_VERSION_ghc(9,14,0)
childrenNamed parent =
  LookupChildren
    ParentGRE {parentGRE_name = parent.gre_name, parentGRE_info = parent.gre_info}
#else
childrenNamed parent o =
  LookupChildren
    o
    LookupChild
      { wantedParent = greName parent,
        lookupDataConFirst = False,
        prioritiseParent = True
      }
#endif

-- | An occurrence of a local variable, after renaming: where it is and
-- the binder's name. GHC gives local binders internal names.
localVar :: HsExpr GhcRn -> Maybe (SrcSpan, Name)
#if MIN_VERSION_ghc(9,14,0)
localVar e = case e of
  HsVar _ v@(L _ (WithUserRdr _ n)) | isInternalName n -> Just (getLocA v, n)
  _ -> Nothing
#else
localVar e = case e of
  HsVar _ v@(L _ n) | isInternalName n -> Just (getLocA v, n)
  _ -> Nothing
#endif
