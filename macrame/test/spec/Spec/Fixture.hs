-- | Fixtures: directories of test modules with a golden file.
module Spec.Fixture
  ( -- * Types
    Fixture (..),
    Stages (..),

    -- * Operations
    discover,
    loadFixture,
  )
where

import Control.Monad (filterM, forM)
import Data.List (dropWhileEnd, sort)
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    listDirectory,
    makeAbsolute,
  )
import System.FilePath (takeExtension, (</>))

{- Note [Fixture layout]

A fixture is a directory test/fixtures/<area>/<case>/ with:

- one or more .hs modules, found recursively. Each has a module header
  that matches its path. No Main module: nothing is linked. A fixture
  with no .hs module fails.
- opts (optional): GHC flags separated by whitespace, no quoting.
  Plugin options go here as -fplugin-opt=Macrame:key=value. Don't put
  -fplugin=Macrame, here or in an OPTIONS_GHC pragma: the runner
  injects the plugin itself. It rejects the flag in opts, but can't see
  the pragma, and the plugin would run twice. Flags that make GHC warn
  (deprecated ones, say) fail the fixture.
- first (optional): module paths, separated by spaces. The first line
  lists the modules of a first session, together. The others go to a
  second session that reads their interface files: see
  Note [Staged sessions] in "Spec.Session". It compiles one module at
  a time, in the order of the second line, if there is one: list them
  in dependency order. With no second line, the others are compiled in
  sorted order. The two lines must list every module once; a first
  file that doesn't fit fails the fixture.
- expected.txt: the golden. The diagnostics GHC reports, then the
  other output (the expansion dump), with a blank line between them.
  Empty means nothing was reported, warnings included.
- expected.<major>.txt (optional, like expected.9.14.txt): used instead
  of expected.txt on that GHC, for text that differs between versions.
  --accept writes the file in use, so on a GHC whose text differs,
  create an empty expected.<major>.txt first, or --accept overwrites
  the shared expected.txt.

Every fixture is compiled with -Wall. -Werror only via opts. Only base
and macrame are visible: add -package X to opts for anything else.

A fixture with several modules also runs without code generation,
against the same golden: see Note [Second pass without code] in the
runner's Main.
-}

-- | A fixture, ready to compile.
data Fixture = Fixture
  { -- | Like @smoke/empty@.
    name :: String,
    -- | Absolute.
    dir :: FilePath,
    -- | Relative to 'dir', sorted.
    modules :: [FilePath],
    -- | Words of the opts file.
    flags :: [String],
    -- | How the modules are compiled: from the first file.
    stages :: Stages,
    -- | The golden file to compare with. See Note [Fixture layout].
    golden :: FilePath
  }

-- | How a fixture's modules are compiled. See Note [Fixture layout].
data Stages
  = -- | All together, in one session.
    OneSession
  | -- | In two sessions: the first modules together, then the others
    -- one at a time, in order.
    TwoSessions [FilePath] [FilePath]
  | -- | The first file is wrong: why.
    BadStages String

-- | The stages a first file gives, for some modules. With no first
-- file, one session.
stagesOf :: [FilePath] -> Maybe String -> Stages
stagesOf ms file = case dropWhileEnd null . map words . lines <$> file of
  Nothing -> OneSession
  Just ([] : _) -> BadStages "first: the first line is empty"
  Just [one]
    | all (`elem` ms) one, not (null rest) -> TwoSessions one rest
    | otherwise ->
        BadStages "first: the first line must list some of the modules, not all"
    where
      rest = [m | m <- ms, m `notElem` one]
  Just [one, two]
    | sort (one ++ two) == ms -> TwoSessions one two
    | otherwise -> BadStages "first: the two lines must list every module once"
  Just _ -> BadStages "first: needs one or two lines, none of them empty"

-- | All fixtures under a root, sorted by name.
discover ::
  -- | GHC major version, like @9.10@.
  String ->
  -- | Fixture root.
  FilePath ->
  IO [Fixture]
discover major root = do
  areas <- subdirs root
  names <- forM areas $ \a -> map ((a ++ "/") ++) <$> subdirs (root </> a)
  mapM (loadFixture major root) (sort (concat names))
  where
    subdirs d = sort <$> (filterM (doesDirectoryExist . (d </>)) =<< listDirectory d)

-- | Read one fixture by name.
loadFixture :: String -> FilePath -> String -> IO Fixture
loadFixture major root n = do
  d <- makeAbsolute (root </> n)
  ms <- sort <$> haskellFiles d ""
  let optsFile = d </> "opts"
  hasOpts <- doesFileExist optsFile
  fs <- if hasOpts then words <$> readFile optsFile else pure []
  let firstFile = d </> "first"
  hasFirst <- doesFileExist firstFile
  firstText <- if hasFirst then Just <$> readFile firstFile else pure Nothing
  let override = d </> ("expected." ++ major ++ ".txt")
  hasOverride <- doesFileExist override
  pure
    Fixture
      { name = n,
        dir = d,
        modules = ms,
        flags = fs,
        stages = stagesOf ms firstText,
        golden = if hasOverride then override else d </> "expected.txt"
      }

-- | @.hs@ files under a directory, relative to it.
haskellFiles :: FilePath -> FilePath -> IO [FilePath]
haskellFiles base rel = do
  entries <- listDirectory (base </> rel)
  concat
    <$> forM
      entries
      ( \e -> do
          let r = if null rel then e else rel </> e
          isDir <- doesDirectoryExist (base </> r)
          if isDir
            then haskellFiles base r
            else pure [r | takeExtension e == ".hs"]
      )
