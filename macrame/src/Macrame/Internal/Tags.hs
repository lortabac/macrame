-- | Looking up tags for the readers: a constructor, its type, and
-- whether that type can be a shape.
--
-- See Note [Tags].
module Macrame.Internal.Tags
  ( -- * Tags
    TagContext (..),
    TagTable (..),
    tagContext,
    newTagTable,
    tagLookup,
    constructorLookup,
    tagAnchor,
    shapesOf,
  )
where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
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
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (ppr)
import Macrame.Internal.Declared (Declared (..), Form (..), Written (..), tyConEntity)
import Macrame.Internal.Diagnostic (TagReason (..))
import Macrame.Internal.Reader (TagLookup (..))
import Macrame.Internal.Resolve (Resolved (..), Segment, Split (..), resolveAt, segmentOf)
import Macrame.Internal.Scope
  ( ConstructorOrigin (..),
    Entity (..),
    Resolution (..),
    Scope,
    constructorOrigins,
  )
import Macrame.Internal.Signature
  ( Anchor (..),
    Known (..),
    Reading (..),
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

1. Resolve it as a data constructor, in the scope of a segment: its
   own, or its signature's for a tag in a macro clause. The answer is
   kept, to compare with GHC after renaming.
2. Find its type: from the declarations if local, else from the
   interface. A pattern synonym or a data family instance constructor
   can't be a tag.
3. Learn what the type and its fields declare, once per type.
4. Read the type as a shape, with errors at the tag. If it can't be
   read because of something GHC reports anyway (a name not in scope),
   accept it.

The names inside a local declaration always resolve where the
declaration is, as GHC resolves them.

A tag at a shape in a clause head needs only steps 1 and 2: the shape
is the sort of its place, and the reader of heads checks that the tag
is one of its constructors.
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

-- | The context of a module, for the lookups.
tagContext :: HscEnv -> ModSummary -> Reading -> Split -> [LHsDecl GhcPs] -> TagContext
tagContext env ms reading split decls =
  TagContext
    { env,
      here = ms.ms_mod,
      scopes = reading.scopes,
      splices = split.splices,
      decls,
      origins = constructorOrigins decls
    }

-- | A table that starts with what reading the signatures learned.
newTagTable :: Reading -> IO (IORef TagTable)
newTagTable reading = newIORef TagTable {known = reading.known, resolved = []}

-- | Look up a tag, written in the data namespace, in the scope of a
-- segment. See Note [Tags].
tagLookup :: TagContext -> IORef TagTable -> Segment -> LocatedN RdrName -> IO TagLookup
tagLookup cx ref seg n = do
  found <- constructorLookup cx ref seg n
  case found of
    IsTag c t -> shaped cx ref n c t
    other -> pure other

-- | Steps 1 and 2 of looking up a tag: the constructor and its type,
-- which is not read as a shape. See Note [Tags].
constructorLookup ::
  TagContext -> IORef TagTable -> Segment -> LocatedN RdrName -> IO TagLookup
constructorLookup cx ref seg n = do
  let r = resolveAt cx.scopes seg n
  modifyIORef' ref (\t -> TagTable {known = t.known, resolved = r : t.resolved})
  case r.found of
    NotInScope -> pure (TagRejected TagNotFound)
    Ambiguous e es -> pure (TagAmbiguous e es)
    Found c -> either id (IsTag c) <$> typeOf cx c

-- | Resolve a name where it is written.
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
  writeIORef ref TagTable {known, resolved = table.resolved}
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
    judge known = case readShape known (Just (tagAnchor n)) t of
      Readable _ -> IsTag c t
      Unreadable ds -> TagBadShape ds
      Blocked _ -> IsTag c t

-- | Where errors about a tag's type go: at the tag. They only need a
-- place and a name to show.
tagAnchor :: LocatedN RdrName -> Anchor
tagAnchor n =
  Anchor Written {at = Just (getLocA n), shown = ppr (unLoc n), form = Unsupported []}

-- | The shapes of some tags, and the shapes their fields reach.
shapesOf :: TagTable -> [TagRef] -> Map Entity ShapeDecl
shapesOf table refs = shapesFrom table.known (map (.shape) refs)
