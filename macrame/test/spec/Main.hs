-- | The golden test runner. See Note [Fixture layout] in "Spec.Fixture".
module Main (main) where

import Control.Exception (throwIO, try)
import Control.Monad (forM, when)
import Data.List (isPrefixOf)
import GHC.Driver.Plugins (Plugin)
import Macrame (plugin)
import Spec.Diff (render)
import Spec.Fixture (Fixture (..), Stages (..), discover, loadFixture)
import Spec.Golden (Outcome (..), check)
import Spec.Plugins (definingPlugin, dropLinesPlugin, leftoverPlugin)
import Spec.Samples (samplesPlugin)
import Spec.Session
  ( Captured,
    SessionError (..),
    Toolchain (..),
    compileStaged,
    compileWith,
    findToolchain,
    showSessionError,
    showToolchainError,
  )
import Spec.Unit (Test (..), Verdict (..), tests)
import System.Directory
  ( createDirectory,
    doesPathExist,
    getTemporaryDirectory,
    listDirectory,
    makeAbsolute,
    removeDirectory,
    removeDirectoryRecursive,
  )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, hSetEncoding, stderr, stdout, utf8)
import System.IO.Error (isAlreadyExistsError)

-- | Command line options.
data Options = Options
  { accept :: Bool,
    -- | Run only fixtures whose name starts with one of these. All if empty.
    prefixes :: [String]
  }

main :: IO ()
main = do
  hSetEncoding stdout utf8
  opts <- parseArgs <$> getArgs
  case opts of
    Nothing -> do
      hPutStrLn stderr "usage: spec [--accept] [FIXTURE-PREFIX...]"
      exitWith (ExitFailure 2)
    Just o -> runAll o

parseArgs :: [String] -> Maybe Options
parseArgs args = case args of
  "--accept" : rest -> (\o -> o {accept = True}) <$> names rest
  _ -> names args
  where
    names ns
      | any ("-" `isPrefixOf`) ns = Nothing
      | otherwise = Just Options {accept = False, prefixes = ns}

runAll :: Options -> IO ()
runAll opts = do
  found <- findToolchain
  tc <- case found of
    Left e -> hPutStrLn stderr (showToolchainError e) >> exitFailure
    Right t -> pure t
  runDir <- newRunDir
  let root = "test/fixtures"
  unitResults <- forM (tests tc root (runDir </> "unit")) $ \t -> do
    r <- t.run
    case r of
      Passed -> putStrLn ("ok unit: " ++ t.name) >> pure True
      FailedWith e -> putStrLn ("FAIL unit: " ++ t.name ++ ": " ++ e) >> pure False
  discovered <- discover tc.ghcMajor root
  rendering <- renderingFixture tc root
  let fixtures =
        filter
          (\r -> selected opts r.fixture)
          ( [Run {fixture = f, injected = pluginFor f.name} | f <- discovered]
              ++ [Run {fixture = rendering, injected = samplesPlugin}]
          )
  fixtureResults <- forM fixtures (runFixture opts tc runDir)
  removeIfEmpty (runDir </> "unit")
  removeIfEmpty runDir
  let f = length (filter not fixtureResults)
      u = length (filter not unitResults)
  putStrLn
    ( show (length fixtures)
        ++ " fixtures, "
        ++ show f
        ++ " failed, "
        ++ show (length unitResults)
        ++ " unit tests, "
        ++ show u
        ++ " failed"
    )
  when (f + u > 0) exitFailure

selected :: Options -> Fixture -> Bool
selected opts f = null opts.prefixes || any (`isPrefixOf` f.name) opts.prefixes

{- Note [Rendering fixture]

The fixture rendering/all is not a directory under test/fixtures. It
compiles smoke/empty's module with a test plugin that reports every
sample diagnostic of "Spec.Samples", and compares with
test/rendering/expected.txt. So every message of the plugin is shown in
one golden, before any real fixture can trigger it.
-}

-- | See Note [Rendering fixture].
renderingFixture :: Toolchain -> FilePath -> IO Fixture
renderingFixture tc root = do
  empty <- loadFixture tc.ghcMajor root "smoke/empty"
  golden <- makeAbsolute "test/rendering/expected.txt"
  pure
    Fixture
      { name = "rendering/all",
        dir = empty.dir,
        modules = empty.modules,
        flags = empty.flags,
        stages = OneSession,
        golden = golden
      }

-- | The plugin a fixture is compiled with: the real one, except for a
-- few fixtures that need a test plugin.
pluginFor :: String -> Plugin
pluginFor name = case name of
  "resolve/mismatch" -> definingPlugin
  "sorts/suspended-unseen" -> definingPlugin
  "resolve/leftover" -> leftoverPlugin
  "check/positive-uses" -> dropLinesPlugin
  _ -> plugin

-- | A fixture and the plugin to compile it with.
data Run = Run {fixture :: Fixture, injected :: Plugin}

-- | Compile a fixture with its plugin and check it. True if it passed.
runFixture :: Options -> Toolchain -> FilePath -> Run -> IO Bool
runFixture opts tc runDir run = do
  let f = run.fixture
      buildDir = runDir </> map slash f.name
      slash c = if c == '/' then '-' else c
  case f.stages of
    BadStages why -> putStrLn ("FAIL " ++ f.name ++ ": " ++ why) >> pure False
    OneSession -> compiled f buildDir $ \dir ->
      compileWith run.injected tc f.dir dir f.flags f.modules
    TwoSessions one two -> compiled f buildDir $ \dir ->
      compileStaged run.injected tc f.dir dir f.flags one two
  where
    compiled f buildDir build = do
      createDirectory buildDir
      r <- build buildDir
      judgeRun opts f buildDir r

-- | Check what compiling a fixture gave, and clean up. True if it
-- passed.
judgeRun :: Options -> Fixture -> FilePath -> Either SessionError Captured -> IO Bool
judgeRun opts f buildDir r = do
  outcome <- either (pure . Failed) (check opts.accept f) r
  let failWith msg = do
        putStrLn ("FAIL " ++ f.name ++ msg)
        pure False
      kept = "  build dir kept: " ++ buildDir
      clean = removeDirectoryRecursive buildDir
  case outcome of
    Pass -> putStrLn ("ok " ++ f.name) >> clean >> pure True
    Accepted -> putStrLn ("accepted " ++ f.name) >> clean >> pure True
    Missing -> failWith (": no " ++ f.golden ++ "; run with --accept") <* putStrLn kept
    Mismatch d -> do
      n <- failWith ""
      mapM_ putStrLn (render d)
      putStrLn kept
      pure n
    Failed e -> do
      n <- failWith (": " ++ showSessionError e)
      case e of
        GhcCrash _ -> putStrLn kept
        TimedOut -> putStrLn kept
        -- Nothing was compiled, nothing to look at.
        _ -> clean
      pure n

-- | A new directory macrame-spec-<n> in the temp dir.
newRunDir :: IO FilePath
newRunDir = do
  tmp <- getTemporaryDirectory
  let go :: Int -> IO FilePath
      go n = do
        let d = tmp </> ("macrame-spec-" ++ show n)
        -- Another run may take the name first: then try the next one.
        r <- try (createDirectory d)
        case r of
          Right () -> pure d
          Left e
            | isAlreadyExistsError e -> go (n + 1)
            | otherwise -> throwIO e
  go 0

removeIfEmpty :: FilePath -> IO ()
removeIfEmpty d = do
  exists <- doesPathExist d
  when exists $ do
    entries <- listDirectory d
    when (null entries) (removeDirectory d)
