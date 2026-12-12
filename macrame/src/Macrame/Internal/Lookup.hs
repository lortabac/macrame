-- | Looking up a name where a macro is needed: after @expand@, or
-- passed by name.
module Macrame.Internal.Lookup
  ( -- * Macro names
    macroLookup,
    localMacroName,

    -- * Internal
    asValue,
  )
where

import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Name.Occurrence (OccName, isDataOcc, mkDataOccFS, mkVarOccFS, occNameFS)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc (GenLocated (..))
import GHC.Utils.Lexeme (isLexCon)
import Macrame.Internal.Check (MacroLookup (..))
import Macrame.Internal.Clause (Definition (..), Group (..))
import Macrame.Internal.Resolve (Resolved (..), Segment, resolveAt)
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Macrame.Internal.Signature
  ( Imported (..),
    Macros (..),
    ReadyMacro (..),
    Verdict (..),
    importedMacroSort,
  )
import Macrame.Internal.Tags (TagContext (..), TagTable (..))

-- | Look up a macro name in the scope of a segment. The name is
-- resolved as a value, however it was written, and the answer goes to
-- the table, to compare with GHC.
--
-- A local name is, in this order: a suspended macro (the set given), a
-- ready macro, a macro with errors of its own, or not a macro. An
-- imported one is a macro when the type of its value is a sort.
--
-- Known limits: a macro whose signature has no clauses has no value,
-- so it is not in scope. An imported value defined as another macro
-- (@alias = swap@) has the type of a macro, so it reads as one.
macroLookup ::
  TagContext ->
  IORef TagTable ->
  Macros ->
  [Group] ->
  Set OccName ->
  Segment ->
  LocatedN RdrName ->
  IO MacroLookup
macroLookup cx ref ms groups held seg (L l r) = do
  let resolved = resolveAt cx.scopes seg (L l (asValue r))
  modifyIORef' ref (\t -> TagTable {known = t.known, resolved = resolved : t.resolved})
  case resolved.found of
    NotInScope -> pure MacroNotInScope
    Ambiguous e es -> pure (MacroAmbiguous e es)
    Found e
      | e.home == cx.here -> pure (local e)
      | isDataOcc e.occ -> pure NotMacro
      | otherwise -> do
          table <- readIORef ref
          i <- importedMacroSort cx.env table.known e
          modifyIORef' ref (\t -> TagTable {known = i.known, resolved = t.resolved})
          pure $ case i.verdict of
            Readable s -> IsMacro e s
            Unreadable _ -> NotMacro
            Blocked _ -> MacroHeld e.occ
  where
    local e
      | Set.member e.occ held = MacroHeld e.occ
      | m : _ <- [m | m <- ms.ready, m.definition.name == e.occ] = IsMacro e m.sort
      | any (\g -> g.name == e.occ) groups = MacroSkipped
      | otherwise = NotMacro

-- | The local name a macro name resolves to, in the scope of a
-- segment, as 'macroLookup' resolves it. Nothing for an imported name
-- or one not found. Records nothing in the table.
--
-- An uppercase name resolves as a data constructor, so it never gives
-- the name of a macro.
localMacroName :: TagContext -> Segment -> LocatedN RdrName -> Maybe OccName
localMacroName cx seg (L l r) = case (resolveAt cx.scopes seg (L l (asValue r))).found of
  Found e | e.home == cx.here -> Just e.occ
  _ -> Nothing

-- | The same name in a value namespace: an uppercase one as a data
-- constructor, any other as a variable. A name after @expand@ in a type
-- is parsed as a type name.
asValue :: RdrName -> RdrName
asValue r = case r of
  Unqual o -> Unqual (respell (occNameFS o))
  Qual m o -> Qual m (respell (occNameFS o))
  _ -> r
  where
    respell fs
      | isLexCon fs = mkDataOccFS fs
      | otherwise = mkVarOccFS fs
