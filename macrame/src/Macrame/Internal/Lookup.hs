-- | Looking up a name where a macro is needed: after @expand@, or
-- passed by name.
module Macrame.Internal.Lookup
  ( -- * Macro names
    macroLookup,
    localMacroName,
  )
where

import Data.IORef (IORef)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Name.Occurrence (OccName, isDataOcc)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc (GenLocated (..))
import Macrame.Internal.Check (MacroLookup (..))
import Macrame.Internal.Clause (Definition (..), Group (..))
import Macrame.Internal.Load (fetch, importedSort, listsMacro, unreadableMacro)
import Macrame.Internal.Resolve (Resolved (..), Segment, resolveAt)
import Macrame.Internal.Scope (Entity (..), Resolution (..), asValue, entities, resolve)
import Macrame.Internal.Signature (Macros (..), ReadyMacro (..), Verdict (..))
import Macrame.Internal.Stub (descOfEntity)
import Macrame.Internal.Tags (TagContext (..), TagTable (..), recordUsedName)

-- | Look up a macro name in the scope of a segment. The name is
-- resolved as a value, however it was written, and the answer goes to
-- the table, to compare with GHC and to mark as used.
--
-- A local name is, in this order: a suspended macro (the set given), a
-- ready macro, a macro with errors of its own, or not a macro.
--
-- An imported name is a macro when the type of its value is a sort,
-- and then, in this order:
--
-- - descOf is a macro: it has no table, it is known by its entity;
-- - if it reaches the module only through @{-# SOURCE #-}@ imports, it
--   can't be used: its module may not be compiled yet, so it has no
--   table to read;
-- - if its module has no macro table, it can't be used either;
-- - if the table has no clauses for it, it is not a macro: a value
--   defined as another macro (@alias = swap@) has the type of one;
-- - else it is a macro.
--
-- An imported value whose type does not read as a sort is not a macro,
-- unless its signature names a type the plugin can't read and its table
-- lists it, or it has no table: then that is the error. One whose
-- signature names a type of this module with a name not in scope is
-- suspended.
--
-- Known limit: a macro whose signature has no clauses has no value,
-- so it is not in scope.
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
  recordUsedName ref resolved
  case resolved.found of
    NotInScope -> pure MacroNotInScope
    Ambiguous e es -> pure (MacroAmbiguous e es)
    Found e
      | e.home == cx.here -> pure (local e)
      | isDataOcc e.occ -> pure NotMacro
      | otherwise -> do
          v <- importedSort cx ref e
          case v of
            Readable s
              | e == descOfEntity -> pure (IsMacro e s)
              | throughSourceOnly cx seg (L l (asValue r)) e -> pure ThroughSource
              | otherwise -> do
                  stored <- fetch cx.env ref e.home
                  pure $ case stored of
                    Nothing -> NoTableIn e.home
                    Just t
                      | listsMacro t e -> IsMacro e s
                      | otherwise -> NotMacro
            Unreadable ds -> unreadableMacro cx ref e ds
            Blocked _ -> pure (MacroHeld e.occ)
  where
    local e
      | Set.member e.occ held = MacroHeld e.occ
      | m : _ <- [m | m <- ms.ready, m.definition.name == e.occ] = IsMacro e m.sort
      | any (\g -> g.name == e.occ) groups = MacroSkipped
      | otherwise = NotMacro

-- | Whether a name reaches the module only through
-- @{-# SOURCE #-}@ imports. The name is the one looked up.
throughSourceOnly :: TagContext -> Segment -> LocatedN RdrName -> Entity -> Bool
throughSourceOnly cx seg n@(L _ r) e =
  e `elem` entities (resolve cx.sourceScope r)
    && e `notElem` entities (resolveAt cx.batchScopes seg n).found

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
