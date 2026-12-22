-- | Looking up tags for the readers: a constructor, its type, and
-- whether that type can be a shape.
--
-- See Note [Tags].
module Macrame.Internal.Tags
  ( -- * Tags
    TagContext (..),
    TagTable (..),
    ResolvedName (..),
    NameUse (..),
    tagContext,
    newTagTable,
    recordResolved,
    recordUsedName,
    learned,
    fetched,
    typeModules,
    tagLookup,
    constructorLookup,
    tagLookupWith,
    constructorLookupWith,
    tagAnchor,
    shapesOf,
    learnType,
    localDeclaredOf,
  )
where

import Control.Monad (unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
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
   kept, to compare with GHC after renaming and to mark as used.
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
    -- | The scopes without the @{-# SOURCE #-}@ imports.
    batchScopes :: NonEmpty Scope,
    -- | What the @{-# SOURCE #-}@ imports bring.
    sourceScope :: Scope,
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
    -- | Every macro name, tag and descOf type resolved, last first.
    resolved :: [ResolvedName],
    -- | Every module whose macro table was fetched.
    tables :: Set Module,
    -- | Every module whose constructors or types a tag lookup used.
    typed :: Set Module
  }

-- | A name the lookups resolved.
data ResolvedName = ResolvedName {resolved :: Resolved, use :: NameUse}

-- | Whether the module used a resolved name.
data NameUse
  = -- | A macro name or a tag: marked as used. See
    -- Note [Names macros use] in "Macrame.Internal.Rename".
    MarkedUsed
  | -- | The type after descOf: only compared with GHC.
    OnlyCompared

-- | The context of a module, for the lookups.
tagContext :: HscEnv -> ModSummary -> Reading -> Split -> [LHsDecl GhcPs] -> TagContext
tagContext env ms reading split decls =
  TagContext
    { env,
      here = ms.ms_mod,
      scopes = reading.scopes,
      batchScopes = reading.batchScopes,
      sourceScope = reading.sourceScope,
      splices = split.splices,
      decls,
      origins = constructorOrigins decls
    }

-- | A table that starts with what reading the signatures learned.
newTagTable :: Reading -> IO (IORef TagTable)
newTagTable reading =
  newIORef
    TagTable {known = reading.known, resolved = [], tables = Set.empty, typed = Set.empty}

-- | Add a name resolved, to compare with GHC and, if used, to mark.
recordResolved :: IORef TagTable -> NameUse -> Resolved -> IO ()
recordResolved ref u r = modifyIORef' ref $ \t ->
  TagTable
    { known = t.known,
      resolved = ResolvedName r u : t.resolved,
      tables = t.tables,
      typed = t.typed
    }

-- | Add a macro name or a tag, to compare with GHC and to mark as used.
recordUsedName :: IORef TagTable -> Resolved -> IO ()
recordUsedName ref = recordResolved ref MarkedUsed

-- | Replace what the reader knows.
learned :: IORef TagTable -> Known -> IO ()
learned ref k = modifyIORef' ref $ \t ->
  TagTable {known = k, resolved = t.resolved, tables = t.tables, typed = t.typed}

-- | Add a module whose macro table was fetched.
fetched :: IORef TagTable -> Module -> IO ()
fetched ref m = modifyIORef' ref $ \t ->
  TagTable
    { known = t.known,
      resolved = t.resolved,
      tables = Set.insert m t.tables,
      typed = t.typed
    }

-- | Add modules whose constructors or types a tag lookup used.
usedTypesOf :: IORef TagTable -> [Module] -> IO ()
usedTypesOf ref ms = modifyIORef' ref $ \t ->
  TagTable
    { known = t.known,
      resolved = t.resolved,
      tables = t.tables,
      typed = Set.union (Set.fromList ms) t.typed
    }

-- | Every module whose constructors or types the lookups used: the
-- tags looked up, and every type met while reading shapes and sorts.
typeModules :: TagTable -> Set Module
typeModules t = t.typed <> Set.map (.home) (Map.keysSet t.known.declared)

-- | Look up a tag, written in the data namespace, in the scope of a
-- segment. See Note [Tags].
tagLookup :: TagContext -> IORef TagTable -> Segment -> LocatedN RdrName -> IO TagLookup
tagLookup cx ref seg n = constructorLookup cx ref seg n >>= tagFrom cx ref n

-- | Look up a tag with the resolver given, which records nothing. For
-- clauses of another module, whose names were resolved there.
tagLookupWith ::
  TagContext ->
  IORef TagTable ->
  (LocatedN RdrName -> Resolution) ->
  LocatedN RdrName ->
  IO TagLookup
tagLookupWith cx ref res n = constructorLookupWith cx ref res n >>= tagFrom cx ref n

-- | Steps 3 and 4 of looking up a tag, after its constructor.
tagFrom :: TagContext -> IORef TagTable -> LocatedN RdrName -> TagLookup -> IO TagLookup
tagFrom cx ref n found = case found of
  IsTag c t -> shaped cx ref n c t
  other -> pure other

-- | Steps 1 and 2 of looking up a tag: the constructor and its type,
-- which is not read as a shape. See Note [Tags].
constructorLookup ::
  TagContext -> IORef TagTable -> Segment -> LocatedN RdrName -> IO TagLookup
constructorLookup cx ref seg n = do
  let r = resolveAt cx.scopes seg n
  recordUsedName ref r
  constructorFrom cx ref r.found

-- | 'constructorLookup' with the resolver given, which records
-- nothing.
constructorLookupWith ::
  TagContext ->
  IORef TagTable ->
  (LocatedN RdrName -> Resolution) ->
  LocatedN RdrName ->
  IO TagLookup
constructorLookupWith cx ref res n = constructorFrom cx ref (res n)

-- | Step 2 of looking up a tag, once it is resolved. The modules of the
-- constructor and its type go to the table.
constructorFrom :: TagContext -> IORef TagTable -> Resolution -> IO TagLookup
constructorFrom cx ref found = case found of
  NotInScope -> pure (TagRejected TagNotFound)
  Ambiguous e es -> pure (TagAmbiguous e es)
  Found c -> do
    t <- typeOf cx c
    usedTypesOf ref (c.home : [e.home | Right e <- [t]])
    pure (either id (IsTag c) t)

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
  learnType cx ref t
  known <- (.known) <$> readIORef ref
  pure $ case Map.lookup t known.declared of
    Just (DataType _) -> judge known
    Just SourceOnly -> judge known
    _ -> TagRejected TagNotFound
  where
    judge known = case readShape known (Just (tagAnchor n)) t of
      Readable _ -> IsTag c t
      Unreadable ds -> TagBadShape ds
      Blocked _ -> IsTag c t

-- | Learn what a type and its fields declare, if it is not known yet.
-- A shape is read from what is known: a clause can name a shape that
-- no signature names, like that of a list of constructors written out.
learnType :: TagContext -> IORef TagTable -> Entity -> IO ()
learnType cx ref t = do
  table <- readIORef ref
  unless (Map.member t table.known.declared) $ do
    k <-
      gatherWith
        (lookupEntity cx.env)
        (localDeclaredOf cx)
        table.known
        [t]
    learned ref k {cyclic = markCycles cx.here k.declared}

-- | What a local entity declares, from the module's declarations,
-- whose names resolve where they are written.
localDeclaredOf :: TagContext -> Entity -> Maybe Declared
localDeclaredOf cx = localDeclared cx.here (resolve cx) cx.decls

-- | Where errors about a tag's type go: at the tag. They only need a
-- place and a name to show.
tagAnchor :: LocatedN RdrName -> Anchor
tagAnchor n =
  Anchor Written {at = Just (getLocA n), shown = ppr (unLoc n), form = Unsupported []}

-- | The shapes of some tags, and the shapes their fields reach.
shapesOf :: TagTable -> [TagRef] -> Map Entity ShapeDecl
shapesOf table refs = shapesFrom table.known (map (.shape) refs)
