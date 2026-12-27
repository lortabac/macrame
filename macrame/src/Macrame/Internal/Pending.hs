-- | What the plugin keeps from parsing a module until GHC has renamed
-- it.
--
-- See Note [State between hooks].
module Macrame.Internal.Pending
  ( -- * State
    Key (..),
    Pending (..),
    FirstGroup (..),
    ImportUsed (..),
    Lookup (..),
    remember,
    recall,
    forget,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import GHC.Data.FastString (FastString)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SourceFile (HscSource)
import GHC.Types.SrcLoc (RealSrcSpan, SrcSpan)
import GHC.Unit.Module (Module)
import Macrame.Internal.Capture (Recorded, Waiting)
import Macrame.Internal.References (DefinedName)
import Macrame.Internal.Resolve (Groups, Resolved, Segment)
import Macrame.Internal.Scope (Entity)
import Macrame.Internal.Table (Stored, StoredResolution, WrittenSpace)
import Macrame.Internal.Term (ClauseRef)
import System.IO.Unsafe (unsafePerformIO)

{- Note [State between hooks]

GHC gives a plugin no way to pass data from parsedResultAction to
renamedResultAction: the parse result has no slot for it, and the
HscEnv is not handed back. So the state lives in a global IORef, keyed
by module and source kind, as GHC keys modules (a boot file and its
module share a Module). The IORef is changed atomically, for -j.

parsedResultAction writes the key every time it runs: a new entry or a
delete, on every path (parse errors, bad options, plugin errors). So
an entry left by an earlier compile of the same module in the same
process (a module that stopped before renaming, a test runner that
compiles many modules of the same name, a GHCi reload) is never
checked against another module's environment.

Every module that parses with no error leaves an entry, even with
nothing to check: it carries the macro table to the typechecker hook.

Entries hold no options: the later hooks parse their option list
again.
-}

-- | A module being compiled.
data Key = Key {home :: Module, source :: HscSource}
  deriving (Eq, Ord)

-- | What is left to check for a module.
data Pending = Pending
  { -- | The module's file, as positions name it. Nothing if unknown:
    -- then each group takes the next segment.
    file :: Maybe FastString,
    -- | The top-level splices.
    splices :: [RealSrcSpan],
    -- | The top-level splices an expansion generated.
    generatedSpliceSpans :: [RealSrcSpan],
    -- | Names not yet compared with GHC.
    resolved :: [Resolved],
    -- | The names that suspend macros: those of signatures, and of the
    -- local declarations that signatures and tags lead to, that the
    -- plugin found not in scope or ambiguous. GHC should report each
    -- one. See Note [Stand-ins] in "Macrame.Internal.Expand".
    suspending :: [Resolved],
    -- | The names the lines of the module define, each with the first
    -- line that does: a name GHC finds and the plugin did not may come
    -- from one.
    generated :: Map DefinedName SrcSpan,
    -- | Where stand-ins are: the typechecker hook reports any that
    -- survived. See Note [Stand-ins] in "Macrame.Internal.Expand".
    standIns :: [SrcSpan],
    -- | Where the comparison is.
    groups :: Groups,
    -- | This module's macro table, written to the interface, or kept
    -- in memory without code generation. Every module gets one.
    table :: Stored,
    -- | What to do at the first group. Nothing once done.
    firstGroup :: Maybe FirstGroup,
    -- | Files the expansions depend on. See
    -- Note [Table dependencies] in "Macrame.Internal.Plugin".
    dependencies :: [FilePath],
    -- | The names of the bodies to look up. See
    -- Note [Looking names up] in "Macrame.Internal.Rename".
    lookups :: [Lookup],
    -- | The segments that had a group of their own.
    ownGroup :: Set Segment,
    -- | The references found so far, by clause, spelling and name
    -- space.
    references :: Map ClauseRef (Map (String, WrittenSpace) StoredResolution),
    -- | Names of this module's clauses to check for capture. See
    -- Note [Captured names] in "Macrame.Internal.Capture".
    ownLandings :: [Recorded],
    -- | Names of this module's clauses that GHC resolved to a local
    -- before the lookups found them at the top level. See
    -- Note [Captured names] in "Macrame.Internal.Capture".
    waiting :: [Waiting]
  }

-- | What the renamer hook does at its first group only: that group's
-- environment has all imports.
data FirstGroup = FirstGroup
  { -- | Names of this module to keep alive. See Note [Kept names] in
    -- "Macrame.Internal.Plugin".
    keep :: [Entity],
    -- | Imported names the module used through macro names and tags.
    -- See Note [Names macros use] in "Macrame.Internal.Rename".
    imported :: [ImportUsed]
  }

-- | An imported name used through a macro name or a tag, as written.
data ImportUsed = ImportUsed {name :: RdrName, entity :: Entity}
  deriving (Eq)

-- | A name of a body, to look up after renaming.
data Lookup = Lookup
  { name :: RdrName,
    writtenSpace :: WrittenSpace,
    -- | The segment of the macro's signature: the scope the body sees.
    segment :: Segment,
    clause :: ClauseRef
  }

store :: IORef (Map Key Pending)
store = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE store #-}

-- | Keep the state of a module, in place of any older one.
remember :: Key -> Pending -> IO ()
remember k p = atomicModifyIORef' store (\m -> (Map.insert k p m, ()))

-- | The state of a module, if any.
recall :: Key -> IO (Maybe Pending)
recall k = Map.lookup k <$> readIORef store

-- | Drop the state of a module.
forget :: Key -> IO ()
forget k = atomicModifyIORef' store (\m -> (Map.delete k m, ()))
