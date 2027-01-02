-- | The golden test runner. See Note [Fixture layout] in "Spec.Fixture".
module Main (main) where

import Control.Exception (throwIO, try)
import Control.Monad (forM, when)
import Data.List (isPrefixOf)
import GHC.Driver.Plugins (Plugin)
import GHC.Types.Name.Occurrence (mkTcOcc)
import GHC.Unit.Module (mkModuleName)
import Macrame (plugin)
import Macrame.Internal.Load (forgetAll)
import Spec.Diff (render)
import Spec.Fixture (Fixture (..), Stages (..), discover, loadFixture)
import Spec.Golden (Outcome (..), check)
import Spec.Plugins (definingPlugin, leftoverPlugin, removingPlugin, skipping)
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
          ( concat [runsOf f (pluginFor f.name) | f <- discovered]
              ++ [Run {fixture = rendering, injected = samplesPlugin, pass = WithCode}]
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
-- few fixtures that need a test plugin. The library modules of
-- example/json are compiled without it: they are plain helpers, a fake
-- aeson and the shapes.
pluginFor :: String -> Plugin
pluginFor name = case name of
  "resolve/mismatch" -> definingPlugin
  "sorts/suspended-unseen" -> definingPlugin
  "resolve/leftover" -> leftoverPlugin
  "tables/no-plugin" -> skipping (mkModuleName "Lib") plugin
  "example/json" ->
    skipping
      (mkModuleName "Examples.Json.Shapes")
      (skipping (mkModuleName "Examples.Json.Value") plugin)
  "descof/compared-with-ghc" -> removingPlugin (mkTcOcc "Gen")
  "descof/compared-with-ghc-variable" -> removingPlugin (mkTcOcc "Gen")
  "descof/compared-with-ghc-built-name" -> removingPlugin (mkTcOcc "Gen")
  "descof/compared-with-ghc-clause-names" -> removingPlugin (mkTcOcc "Gen")
  _ -> plugin

{- Note [Second pass without code]

Every fixture with more than one module, and no -fno-code in its own
opts, runs a second time with -fno-code added last. The golden is the
same file: a module checked without code generation must give the same
result, macros of other modules included.

In that pass all modules go to one session, staged fixtures too:
without code no interface file is written, and a second process can't
see the tables kept in memory by the first.

The runner picks the interpreter for -fbyte-code only when the backend
still generates code, so -fno-code wins wherever it stands. Opts with
both flags fail the fixture: the reader of the opts would expect the
last one to win.

--accept never writes from this pass.
-}

-- | How a fixture is compiled. See Note [Second pass without code].
data Pass = WithCode | WithoutCode

-- | A fixture, the plugin to compile it with, and how.
data Run = Run {fixture :: Fixture, injected :: Plugin, pass :: Pass}

-- | The runs of a fixture: with code, then without code if it gets a
-- second pass. See Note [Second pass without code].
runsOf :: Fixture -> Plugin -> [Run]
runsOf f p =
  Run {fixture = f, injected = p, pass = WithCode}
    : [ Run {fixture = f, injected = p, pass = WithoutCode}
      | length f.modules > 1,
        noCode `notElem` f.flags
      ]

-- | The flag of the second pass.
noCode :: String
noCode = "-fno-code"

-- | Compile a fixture with its plugin and check it. True if it passed.
--
-- Each run stands for a new process: the tables of earlier runs are
-- forgotten. Fixtures share module names, and some share their sources.
runFixture :: Options -> Toolchain -> FilePath -> Run -> IO Bool
runFixture opts tc runDir run = do
  forgetAll
  let f0 = run.fixture
      (f, buildDir, opts') = case run.pass of
        WithCode -> (f0, runDir </> map slash f0.name, opts)
        WithoutCode ->
          ( f0
              { name = f0.name ++ " (" ++ noCode ++ ")",
                flags = f0.flags ++ [noCode],
                stages = case f0.stages of
                  BadStages why -> BadStages why
                  _ -> OneSession
              },
            runDir </> (map slash f0.name ++ "-no-code"),
            opts {accept = False}
          )
      slash c = if c == '/' then '-' else c
  if all (`elem` f0.flags) [noCode, "-fbyte-code"]
    then
      putStrLn ("FAIL " ++ f.name ++ ": opts has both -fno-code and -fbyte-code")
        >> pure False
    else case f.stages of
      BadStages why -> putStrLn ("FAIL " ++ f.name ++ ": " ++ why) >> pure False
      OneSession -> compiled opts' f buildDir $ \dir ->
        compileWith run.injected tc f.dir dir f.flags f.modules
      TwoSessions one two -> compiled opts' f buildDir $ \dir ->
        compileStaged run.injected tc f.dir dir f.flags one two
  where
    compiled o f buildDir build = do
      createDirectory buildDir
      r <- build buildDir
      judgeRun o f buildDir r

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
