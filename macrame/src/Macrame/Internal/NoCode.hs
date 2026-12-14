-- | Macro tables of modules compiled without code generation: kept in
-- memory, since GHC drops the annotation.
--
-- See Note [Without code generation].
module Macrame.Internal.NoCode
  ( -- * Kept tables
    SourceHash (..),
    Generation,
    Kept (..),
    keepTable,
    keptTable,

    -- * Modules without code
    Code (..),
    codeOf,
    exposeKept,

    -- * For tests
    keptModules,
    forgetTables,
  )
where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Driver.Backend (backendGeneratesCode)
import GHC.Driver.DynFlags (DynFlags (..))
import GHC.Fingerprint (Fingerprint)
import GHC.Tc.Types (TcGblEnv (..), TcM)
import GHC.Tc.Utils.Monad (readTcRef)
import GHC.Types.Id (idName, isExportedId, setIdExported)
import GHC.Types.Name (isExternalName)
import GHC.Types.Name.Set (elemNameSet)
import GHC.Types.SourceFile (HscSource (..))
import GHC.Types.TypeEnv (extendTypeEnvWithIds, typeEnvIds)
import GHC.Unit.Module (Module)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import Macrame.Internal.Table (Packed, Stored, pack)
import System.IO.Unsafe (unsafePerformIO)

{- Note [Without code generation]

Under -fno-code (Haddock, cabal repl --repl-options=-fno-code) GHC
drops module annotations, so the table is lost. It also drops the
top-level values a module does not export, so the stubs of unexported
macros are lost too. Types and constructors stay.

GHC decides per module: under -fno-code the modules that a module
with TemplateHaskell or QuasiQuotes imports, directly or not, still
get code, and keep their annotation as usual. 'codeOf' asks the
module's own flags.

For a module without code the typechecker hook does two more things:

- It keeps the packed table in memory, for the rest of the process,
  under the module and the hash of its source file. A user reads the
  annotation first, and the kept table only if there is none (see
  Note [Loading macros] in "Macrame.Internal.Load"). It takes the kept
  table only if the hash equals the interface's source hash, or the
  module graph's (see below). So a table left by another source with the same
  module name (GHCi, a test runner) counts as no table. The same
  source compiled again without the plugin, in the same process, does
  pick up the kept table: harmless, and only tests do that.
- It marks as exported every value in tcg_keep (see Note [Kept names]
  in "Macrame.Internal.Plugin"). GHC then keeps them with the module,
  as the desugarer does with code. The export list is not changed:
  they can't be imported or documented. Only names with an external
  name: other Ids (dictionaries, say) make GHC panic.

On 9.10 and 9.12 the interface hash of a module without code does not
change with its flags (-D, -X): the annotation is not there to change
it. So a table cached by "Macrame.Internal.Load" also remembers which
kept table it came from. Each kept table gets a new 'Generation' from
one counter for the whole process, never reset.

From 9.14 an interface may have no source hash: -fno-write-if-self-recomp
leaves it out. Then the hash comes from the module graph, which has the
module's summary when it was compiled in this session. Without either
(one-shot mode) there is no table, and a user reports that the module
has no macro table.

A module that fails after the table is kept (a name mismatch reported
by the same hook, say) leaves its entry. That's harmless: its users
are not compiled, and the next compile of the module replaces it.

The order matters: keeping the table and marking the values are the
last things the plugin does for a module. Whatever changes the
pending table or adds to tcg_keep must come before, or it is lost
without code, while nothing fails with code.

Kept tables die with the process. A module checked without code by an
earlier run of the compiler (an interface written with -fno-code
-fwrite-interface) has no table.
-}

-- | The hash of a module's source file.
newtype SourceHash = SourceHash Fingerprint
  deriving (Eq, Show)

-- | Tells kept tables apart. Never the same twice in a process.
newtype Generation = Generation Word
  deriving (Eq, Show)

-- | A table kept in memory. Strict: the store holds packed bytes, not
-- the table they come from.
data Kept = Kept
  { -- | The source it was built from.
    source :: !SourceHash,
    -- | Which kept table this is.
    generation :: !Generation,
    -- | The table.
    table :: !Packed
  }

-- | All kept tables.
data Tables = Tables
  { -- | The generation of the next table kept. Strict, so no chain of
    -- thunks builds up.
    next :: !Generation,
    -- | The table kept for each module.
    kept :: !(Map Module Kept)
  }

-- | A global IORef, as in "Macrame.Internal.Pending". Writes are
-- atomic, for -j.
tables :: IORef Tables
tables = unsafePerformIO (newIORef Tables {next = Generation 0, kept = Map.empty})
{-# NOINLINE tables #-}

-- | Keep a module's table, in place of any older one.
keepTable :: Module -> SourceHash -> Stored -> IO ()
keepTable m h s = atomicModifyIORef' tables add
  where
    add t =
      let Generation g = t.next
          k = Kept {source = h, generation = t.next, table = pack s}
       in (Tables {next = Generation (g + 1), kept = Map.insert m k t.kept}, ())

-- | The table kept for a module, if it was built from this source.
keptTable :: Module -> SourceHash -> IO (Maybe Kept)
keptTable m h = do
  t <- readIORef tables
  pure $ case Map.lookup m t.kept of
    Just k | k.source == h -> Just k
    _ -> Nothing

-- | Whether GHC generates code for a module.
data Code = Generated | NotGenerated

-- | Whether GHC generates code for the module being compiled. A boot
-- file counts as generated: it shares its 'Module' with the real
-- module, and must not keep a table.
codeOf :: ModSummary -> Code
codeOf ms
  | ms.ms_hsc_src == HsSrcFile,
    not (backendGeneratesCode ms.ms_hspp_opts.backend) =
      NotGenerated
  | otherwise = Generated

-- | Mark the values in tcg_keep as exported, so GHC keeps them without
-- code. See Note [Without code generation].
exposeKept :: TcGblEnv -> TcM TcGblEnv
exposeKept env = do
  keep <- readTcRef env.tcg_keep
  let te = env.tcg_type_env
      shown =
        [ setIdExported i
        | i <- typeEnvIds te,
          isExternalName (idName i),
          not (isExportedId i),
          idName i `elemNameSet` keep
        ]
  pure env {tcg_type_env = extendTypeEnvWithIds te shown}

-- | The modules with a kept table.
keptModules :: IO [Module]
keptModules = Map.keys . (.kept) <$> readIORef tables

-- | Drop every kept table. The generation counter goes on.
forgetTables :: IO ()
forgetTables = atomicModifyIORef' tables (\t -> (t {kept = Map.empty}, ()))
