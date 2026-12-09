-- | The golden test runner. See Note [Fixture layout] in "Spec.Fixture".
module Main (main) where

import Control.Exception (throwIO, try)
import Control.Monad (forM, when)
import Data.List (isPrefixOf)
import Spec.Diff (render)
import Spec.Fixture (Fixture (..), discover)
import Spec.Golden (Outcome (..), check)
import Spec.Session
  ( SessionError (..),
    Toolchain (..),
    compile,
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
  fixtures <- filter (selected opts) <$> discover tc.ghcMajor root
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

-- | Compile and check one fixture. True if it passed.
runFixture :: Options -> Toolchain -> FilePath -> Fixture -> IO Bool
runFixture opts tc runDir f = do
  let buildDir = runDir </> map slash f.name
      slash c = if c == '/' then '-' else c
  createDirectory buildDir
  r <- compile tc f.dir buildDir f.flags f.modules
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
