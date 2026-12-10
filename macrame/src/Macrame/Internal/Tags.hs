-- | Looking up tags for the readers: a constructor, its type, and
-- whether that type can be a shape.
--
-- See Note [Tags].
module Macrame.Internal.Tags
  ( -- * Tags
    TagContext (..),
    TagTable (..),
    tagLookup,
    shapesOf,
  )
where

import Data.IORef (IORef, modifyIORef', readIORef, writeIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Core.ConLike (ConLike (..))
import GHC.Core.DataCon (dataConTyCon)
import GHC.Core.TyCon (isFamInstTyCon)
import GHC.Data.Maybe (MaybeErr (..))
import GHC.Driver.Env (HscEnv (..))
import GHC.Hs (GhcPs, LHsDecl)
import GHC.Iface.Env (lookupNameCache)
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Tc.Utils.Env (lookupGlobal_maybe)
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (RealSrcSpan, unLoc)
import GHC.Types.TyThing (TyThing (..))
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable (ppr)
import Macrame.Internal.Declared (Declared (..), Form (..), Written (..), tyConEntity)
import Macrame.Internal.Diagnostic (TagReason (..))
import Macrame.Internal.Reader (TagLookup (..))
import Macrame.Internal.Resolve (Resolved (..), resolveAt, segmentOf)
import Macrame.Internal.Scope
  ( ConstructorOrigin (..),
    Entity (..),
    Resolution (..),
    Scope,
  )
import Macrame.Internal.Signature
  ( Anchor (..),
    Known (..),
    Verdict (..),
    gatherWith,
    localDeclared,
    lookupEntity,
    markCycles,
    readShape,
    shapesFrom,
  )
import Macrame.Internal.Sort (ShapeDecl)
import Macrame.Internal.Term (TagRef (..))

{- Note [Tags]

A tag is a data constructor whose type is a shape. To check one:

1. Resolve it as a data constructor. The answer is kept, to compare
   with GHC after renaming.
2. Find its type: from the declarations if local, else from the
   interface. A pattern synonym or a data family instance constructor
   can't be a tag.
3. Learn what the type and its fields declare, once per type.
4. Read the type as a shape, with errors at the tag. If it can't be
   read because of something GHC reports anyway (a name not in scope),
   accept it.
-}

-- | What the lookup needs from the module.
data TagContext = TagContext
  { env :: HscEnv,
    -- | The module being compiled.
    here :: Module,
    scopes :: NonEmpty Scope,
    -- | The spans of the top-level splices.
    splices :: [RealSrcSpan],
    decls :: [LHsDecl GhcPs],
    -- | The local data constructors, from 'decls'.
    origins :: Map OccName ConstructorOrigin
  }

-- | What the lookups learn along the way.
data TagTable = TagTable
  { -- | Grows as tag types are looked up.
    known :: Known,
    -- | Every tag resolved, last first.
    resolved :: [Resolved]
  }

-- | Look up a tag, written in the data namespace. See Note [Tags].
tagLookup :: TagContext -> IORef TagTable -> LocatedN RdrName -> IO TagLookup
tagLookup cx ref n = do
  let r = resolve cx n
  modifyIORef' ref (\t -> t {resolved = r : t.resolved})
  case r.found of
    NotInScope -> pure (TagRejected TagNotFound)
    Ambiguous e es -> pure (TagAmbiguous e es)
    Found c -> do
      ty <- typeOf cx c
      case ty of
        Left l -> pure l
        Right t -> shaped cx ref n c t

resolve :: TagContext -> LocatedN RdrName -> Resolved
resolve cx n = resolveAt cx.scopes (segmentOf cx.splices (getLocA n)) n

-- | The type of a data constructor, or why it can't be a tag.
typeOf :: TagContext -> Entity -> IO (Either TagLookup Entity)
typeOf cx c
  | c.home == cx.here = pure $ case Map.lookup c.occ cx.origins of
      Just (FromData t) -> Right Entity {home = cx.here, occ = t}
      Just FromPatternSynonym -> Left (TagRejected TagPatternSynonym)
      Just FromFamilyInstance -> Left (TagRejected TagFamilyInstance)
      Nothing -> Left (TagRejected TagNotFound)
  | otherwise = do
      name <- lookupNameCache cx.env.hsc_NC c.home c.occ
      found <- lookupGlobal_maybe cx.env name
      pure $ case found of
        Succeeded (AConLike (RealDataCon dc))
          | isFamInstTyCon (dataConTyCon dc) -> Left (TagRejected TagFamilyInstance)
          | otherwise -> Right (tyConEntity (dataConTyCon dc))
        Succeeded (AConLike (PatSynCon _)) -> Left (TagRejected TagPatternSynonym)
        _ -> Left (TagRejected TagNotFound)

-- | Whether the type of constructor c can be a shape.
shaped ::
  TagContext -> IORef TagTable -> LocatedN RdrName -> Entity -> Entity -> IO TagLookup
shaped cx ref n c t = do
  table <- readIORef ref
  known <- learn table.known
  writeIORef ref table {known}
  pure $ case Map.lookup t known.declared of
    Just (DataType _) -> judge known
    Just SourceOnly -> judge known
    _ -> TagRejected TagNotFound
  where
    learn known
      | Map.member t known.declared = pure known
      | otherwise = do
          k <-
            gatherWith
              (lookupEntity cx.env)
              (localDeclared cx.here (resolve cx) cx.decls)
              known
              [t]
          pure k {cyclic = markCycles cx.here k.declared}
    -- Errors only need a place and a name to show: this one is the tag.
    anchor =
      Anchor Written {at = Just (getLocA n), shown = ppr (unLoc n), form = Unsupported []}
    judge known = case readShape known (Just anchor) t of
      Readable _ -> IsTag c t
      Unreadable ds -> TagBadShape ds
      Blocked _ -> IsTag c t

-- | The shapes of some tags, and the shapes their fields reach.
shapesOf :: TagTable -> [TagRef] -> Map Entity ShapeDecl
shapesOf table refs = shapesFrom table.known (map (.shape) refs)
