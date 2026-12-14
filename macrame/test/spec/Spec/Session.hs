{-# LANGUAGE MultiWayIf #-}

-- | Compile fixtures in-process with the GHC API, with the plugin
-- added as a static plugin, and capture what GHC reports.
module Spec.Session
  ( -- * Types
    Toolchain (..),
    ToolchainError (..),
    Captured (..),
    SessionError (..),

    -- * Operations
    findToolchain,
    compile,
    compileWith,
    compileStaged,
    sessionTimeout,

    -- * Messages
    showToolchainError,
    showSessionError,
  )
where

import Control.Exception
  ( IOException,
    SomeAsyncException,
    SomeException,
    fromException,
    throwIO,
    try,
  )
import Control.Exception qualified as Exception
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isSpace)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, intercalate)
import Data.Version (makeVersion, showVersion, versionBranch)
import GHC
  ( GhcLink (..),
    LoadHowMuch (..),
    getSession,
    getSessionDynFlags,
    guessTarget,
    load,
    parseDynamicFlags,
    printException,
    runGhc,
    setSessionDynFlags,
    setTargets,
  )
import GHC qualified
import GHC.Driver.Backend (backendGeneratesCode, interpreterBackend)
import GHC.Driver.Config.Diagnostic (initDiagOpts, initPrintConfig)
import GHC.Driver.DynFlags (DynFlags (..), GeneralFlag (..), gopt)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Errors (printOrThrowDiagnostics)
import GHC.Driver.Errors.Types (GhcMessage (..))
import GHC.Driver.Monad (modifyLogger, modifySession)
import GHC.Driver.Phases (StopPhase (..))
import GHC.Driver.Pipeline (oneShot)
import GHC.Driver.Plugins (Plugin (..), Plugins (..))
import GHC.Types.Error
  ( MessageClass (..),
    Severity (..),
    isEmptyMessages,
    mkLocMessageWarningGroups,
  )
import GHC.Types.SourceError (handleSourceError)
import GHC.Types.SrcLoc (noLoc, unLoc)
import GHC.Unit.Module (moduleNameString)
import GHC.Utils.Logger
  ( LogFlags (..),
    getLogger,
    pushLogHook,
  )
import GHC.Utils.Outputable (renderWithContext)
import Macrame (plugin)
import Macrame.Internal.Compat (mkStaticPlugin)
import Macrame.Internal.Load (forgetAll)
import System.Directory
  ( doesDirectoryExist,
    findExecutable,
    makeAbsolute,
    withCurrentDirectory,
  )
import System.Environment (getExecutablePath, lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.Info (fullCompilerVersion)
import System.Process (readProcess)
import System.Timeout (timeout)

-- | Where GHC and the in-place @macrame@ package are.
data Toolchain = Toolchain
  { -- | GHC's libdir, absolute.
    libdir :: FilePath,
    -- | Cabal's in-place package db with @macrame@, absolute.
    packageDb :: FilePath,
    -- | Like @9.10@. Picks @expected.<major>.txt@ goldens.
    ghcMajor :: String
  }

-- | Why 'findToolchain' failed.
data ToolchainError
  = -- | No libdir for this GHC version.
    NoLibdir String
  | -- | No package db for this GHC version above this executable.
    NoPackageDb String FilePath

-- | What a session reported. See Note [Capturing GHC output].
data Captured = Captured
  { -- | Rendered diagnostics, one entry each, possibly many lines.
    diagnostics :: [String],
    -- | Everything else GHC or the plugin printed.
    output :: [String],
    -- | How often the plugin's parsedResultAction ran.
    parsedModules :: Int,
    -- | The options the plugin got, from its last parsedResultAction.
    pluginOptions :: [String],
    -- | Whether every module compiled.
    allCompiled :: Bool
  }

-- | Why a session didn't run to the end.
data SessionError
  = -- | No module to compile.
    NoModules
  | -- | Flags GHC didn't know.
    BadFlags [String]
  | -- | GHC warned about the flags (rendered warnings). A fixture
    -- shouldn't need deprecated or odd flags.
    FlagWarnings [String]
  | -- | The flags load the plugin, which the runner already injects.
    LoadsPlugin
  | -- | An exception from GHC, shown.
    GhcCrash String
  | -- | The session took longer than 'sessionTimeout'.
    TimedOut

-- | How long one session may take, in seconds.
sessionTimeout :: Int
sessionTimeout = 60

-- | The message for a 'ToolchainError'.
showToolchainError :: ToolchainError -> String
showToolchainError e = case e of
  NoLibdir v ->
    "spec: no GHC libdir: set MACRAME_GHC_LIBDIR or put ghc-" ++ v ++ " on PATH"
  NoPackageDb v exe ->
    "spec: no package db for ghc-"
      ++ v
      ++ " above "
      ++ exe
      ++ ": build with cabal or set MACRAME_PACKAGE_DB"

-- | The message for a 'SessionError'. One line, except for
-- 'FlagWarnings', which adds the warnings below.
showSessionError :: SessionError -> String
showSessionError e = case e of
  NoModules -> "no .hs modules in the fixture"
  BadFlags fs -> "unknown flags in opts: " ++ unwords fs
  FlagWarnings ws -> "opts gives flag warnings:\n" ++ intercalate "\n" ws
  LoadsPlugin ->
    "opts loads the plugin (-fplugin=Macrame); the runner injects it, drop the flag"
  GhcCrash s -> "GHC crashed: " ++ s
  TimedOut -> "timed out after " ++ show sessionTimeout ++ "s"

{- Note [Capturing GHC output]

The session's Logger gets a hook that prints nothing and keeps
everything:

- Diagnostics (MCDiagnostic) are rendered as GHC's own defaultLogAction
  does: same header (file:line:col, severity, flag, code), same
  settings, minus colour and caret. SevIgnore ones are dropped, as GHC
  does.
- Anything else (MCOutput, MCDump, MCInfo, ...) goes to the output
  bucket, rendered without a header. This is where the expansion dump
  lands.

So everything the plugin reports must go through the session Logger
(diagnostics via parsedResultMessages, the dump via logMsg with
MCOutput), never putStrLn. Otherwise the runner doesn't see it.

Plugin options come from -fplugin-opt=Macrame:key=value in a fixture's
opts file. GHC keeps them in pluginModNameOpts even without -fplugin.
Two limits:

- Options are read once per session, so an OPTIONS_GHC pragma with
  -fplugin-opt=Macrame:... inside a fixture module is ignored. Put it
  in opts.
- -fplugin=Macrame (or Macrame.Internal.Plugin) in opts is rejected:
  the plugin would be loaded from the package db and injected, and
  would run twice. The same flag in an OPTIONS_GHC pragma is not
  caught: don't write one.
-}

-- | Find GHC's libdir and the package db, for the GHC this binary was
-- built with.
--
-- Libdir: @MACRAME_GHC_LIBDIR@, else @ghc-<version> --print-libdir@,
-- else @ghc@ if its version matches. Package db: @MACRAME_PACKAGE_DB@,
-- else @packagedb/ghc-<version>@ in a parent of this binary (cabal's
-- layout).
findToolchain :: IO (Either ToolchainError Toolchain)
findToolchain = do
  lib <- findLibdir
  db <- findPackageDb
  case (lib, db) of
    (Left e, _) -> pure (Left e)
    (_, Left e) -> pure (Left e)
    (Right l, Right d) -> do
      l' <- makeAbsolute l
      d' <- makeAbsolute d
      pure (Right Toolchain {libdir = l', packageDb = d', ghcMajor = major})
  where
    version = showVersion fullCompilerVersion
    major = showVersion (makeVersion (take 2 (versionBranch fullCompilerVersion)))
    findLibdir = do
      env <- lookupEnv "MACRAME_GHC_LIBDIR"
      case env of
        Just l -> pure (Right l)
        Nothing -> do
          named <- findExecutable ("ghc-" ++ version)
          plain <- findExecutable "ghc"
          lib <- case (named, plain) of
            (Just exe, _) -> ask exe "--print-libdir"
            (Nothing, Just exe) -> do
              v <- ask exe "--numeric-version"
              if v == Just version then ask exe "--print-libdir" else pure Nothing
            (Nothing, Nothing) -> pure Nothing
          pure (maybe (Left (NoLibdir version)) Right lib)
    findPackageDb = do
      env <- lookupEnv "MACRAME_PACKAGE_DB"
      case env of
        Just d -> pure (Right d)
        Nothing -> do
          exe <- getExecutablePath
          let up = iterate takeDirectory (takeDirectory exe)
              parents = takeWhile (\d -> takeDirectory d /= d) up
              candidates = [p </> "packagedb" </> ("ghc-" ++ version) | p <- parents]
          found <- firstExisting candidates
          pure (maybe (Left (NoPackageDb version exe)) Right found)
    firstExisting [] = pure Nothing
    firstExisting (d : ds) = do
      ok <- doesDirectoryExist d
      if ok then pure (Just d) else firstExisting ds

-- | Run a GHC executable with one flag, trimmed output. Nothing if it
-- fails.
ask :: FilePath -> String -> IO (Maybe String)
ask exe flag = do
  r <- try (readProcess exe [flag] "")
  pure $ case r of
    Left (_ :: IOException) -> Nothing
    Right out -> Just (dropWhileEnd isSpace (dropWhile isSpace out))

-- | Compile some modules of a fixture with the plugin injected.
--
-- Runs in the fixture directory, so diagnostics show paths relative to
-- it and modules of the fixture find each other. Objects and
-- interfaces go to the build dir.
compile ::
  Toolchain ->
  -- | Fixture directory.
  FilePath ->
  -- | Build directory.
  FilePath ->
  -- | Extra GHC flags.
  [String] ->
  -- | Target files, relative to the fixture directory.
  [FilePath] ->
  IO (Either SessionError Captured)
compile = compileWith plugin

-- | Like 'compile', with another plugin injected instead. Tests use it
-- to run plugins that report made-up diagnostics.
compileWith ::
  Plugin ->
  Toolchain ->
  -- | Fixture directory.
  FilePath ->
  -- | Build directory.
  FilePath ->
  -- | Extra GHC flags.
  [String] ->
  -- | Target files, relative to the fixture directory.
  [FilePath] ->
  IO (Either SessionError Captured)
compileWith injected tc dir buildDir flags targets =
  guarded dir flags targets (session Make injected tc buildDir flags targets)

{- Note [Staged sessions]

To read a module's interface file, as a module of another package
does, the runner compiles in two sessions that share the build dir:

1. the first modules, with --make, as 'compileWith' does;
2. the others, in one-shot mode (like ghc -c), one at a time in the
   order given. Each import of a module from step 1 is found as an
   interface file in the build dir, and loaded into the external
   package state, not the home package table.

If the first session fails, the second is skipped. Each session stands
for a process: tables kept in memory by the first are forgotten before
the second.
-}

-- | Compile in two sessions. See Note [Staged sessions].
compileStaged ::
  Plugin ->
  Toolchain ->
  -- | Fixture directory.
  FilePath ->
  -- | Build directory.
  FilePath ->
  -- | Extra GHC flags.
  [String] ->
  -- | First targets, compiled together.
  [FilePath] ->
  -- | Then these, one at a time, in dependency order.
  [FilePath] ->
  IO (Either SessionError Captured)
compileStaged injected tc dir buildDir flags first rest =
  guarded dir flags (first ++ rest) $ do
    one <- session Make injected tc buildDir flags first
    case one of
      Right c
        | c.allCompiled,
          not (null rest) -> do
            forgetAll
            two <- session OneShot injected tc buildDir flags rest
            pure (joined c <$> two)
      _ -> pure one
  where
    -- Both sessions' messages, in order. The options are the same in
    -- both: the last session's are kept.
    joined a b =
      Captured
        { diagnostics = a.diagnostics ++ b.diagnostics,
          output = a.output ++ b.output,
          parsedModules = a.parsedModules + b.parsedModules,
          pluginOptions = b.pluginOptions,
          allCompiled = b.allCompiled
        }

-- | The checks every compile does first, then the sessions in the
-- fixture directory, with a time limit, and GHC's exceptions caught.
guarded ::
  FilePath ->
  [String] ->
  [FilePath] ->
  IO (Either SessionError Captured) ->
  IO (Either SessionError Captured)
guarded dir flags targets run
  | null targets = pure (Left NoModules)
  | loadsPlugin flags = pure (Left LoadsPlugin)
  | otherwise = do
      result <-
        timeout
          (sessionTimeout * 1000000)
          (catchSync (withCurrentDirectory dir run))
      pure $ case result of
        Nothing -> Left TimedOut
        Just (Left e) -> Left (GhcCrash e)
        Just (Right r) -> r
  where
    catchSync :: IO a -> IO (Either String a)
    catchSync act = do
      r <- try act
      case r of
        Right a -> pure (Right a)
        Left (e :: SomeException) -> case fromException e of
          -- Let timeouts and Ctrl-C through.
          Just (_ :: SomeAsyncException) -> throwIO e
          Nothing -> pure (Left (Exception.displayException e))

-- | How a session compiles.
data Mode
  = -- | All targets together, like @ghc --make@.
    Make
  | -- | One file at a time, like @ghc -c@.
    OneShot

-- | One GHC session, in the current directory.
session ::
  Mode ->
  Plugin ->
  Toolchain ->
  FilePath ->
  [String] ->
  [FilePath] ->
  IO (Either SessionError Captured)
session mode injected tc buildDir flags targets = do
  diags <- newIORef []
  outs <- newIORef []
  calls <- newIORef (0 :: Int)
  seen <- newIORef []
  let record lf cls sp doc = case cls of
        MCDiagnostic SevIgnore _ _ -> pure ()
        MCDiagnostic {} ->
          let full = mkLocMessageWarningGroups (log_show_warn_groups lf) cls sp doc
           in modifyIORef' diags (render lf full :)
        _ -> modifyIORef' outs (render lf doc :)
      render lf = renderWithContext (log_default_user_context lf)
  outcome <- runGhc (Just tc.libdir) $ do
    modifyLogger (pushLogHook (\_ -> record))
    dflags0 <- getSessionDynFlags
    logger <- getLogger
    (dflags1, leftover, warns) <-
      parseDynamicFlags logger dflags0 (map noLoc (baseFlags ++ flags))
    if
      | not (null leftover) -> pure (Left (BadFlags (map unLoc leftover)))
      | not (isEmptyMessages warns) -> do
          -- Through the logger, so they are rendered like the rest.
          handleSourceError printException . liftIO $
            printOrThrowDiagnostics
              logger
              (initPrintConfig dflags1)
              (initDiagOpts dflags1)
              (GhcDriverMessage <$> warns)
          ws <- liftIO (readIORef diags)
          pure (Left (FlagWarnings (reverse ws)))
      | otherwise -> do
          -- Through the API, -fbyte-code only sets a flag: the ghc
          -- program picks the backend from it. Do the same, and keep
          -- the bytecode in memory, as GHCi does. -fno-code wins.
          let dflags2
                | gopt Opt_ByteCode dflags1,
                  backendGeneratesCode (backend dflags1) =
                    dflags1
                      { backend = interpreterBackend,
                        ghcLink = LinkInMemory,
                        useUnicode = True
                      }
                | otherwise = dflags1 {ghcLink = NoLink, useUnicode = True}
          void . setSessionDynFlags $ case mode of
            Make -> dflags2
            OneShot -> dflags2 {ghcMode = GHC.OneShot}
          let args =
                [ o
                | (m, o) <- reverse (pluginModNameOpts dflags1),
                  moduleNameString m == "Macrame"
                ]
              counted =
                injected
                  { parsedResultAction = \o ms r -> do
                      liftIO (modifyIORef' calls (+ 1) >> writeIORef seen o)
                      parsedResultAction injected o ms r
                  }
          modifySession $ \env ->
            let ps = (hsc_plugins env) {staticPlugins = [mkStaticPlugin counted args]}
             in env {hsc_plugins = ps}
          handleSourceError (\e -> printException e >> pure (Right False)) $
            case mode of
              Make -> do
                setTargets =<< traverse (\f -> guessTarget f Nothing Nothing) targets
                Right . GHC.succeeded <$> load LoadAllTargets
              OneShot -> do
                env <- getSession
                liftIO (oneShot env NoStop [(f, Nothing) | f <- targets])
                pure (Right True)
  case outcome of
    Left e -> pure (Left e)
    Right ok -> do
      ds <- readIORef diags
      os <- readIORef outs
      n <- readIORef calls
      o <- readIORef seen
      pure . Right $
        Captured
          { diagnostics = reverse ds,
            output = reverse os,
            parsedModules = n,
            pluginOptions = o,
            allCompiled = ok
          }
  where
    baseFlags =
      [ "-package-env",
        "-",
        "-no-user-package-db",
        "-hide-all-packages",
        "-package-db",
        tc.packageDb,
        "-package",
        "base",
        "-package",
        "macrame",
        "-Wall",
        "-v0",
        "-fdiagnostics-color=never",
        "-fprint-error-index-links=never",
        "-fno-diagnostics-show-caret",
        "-outputdir",
        buildDir
      ]

-- | Whether the flags load the plugin by themselves.
loadsPlugin :: [String] -> Bool
loadsPlugin fs =
  any (`elem` ["-fplugin=" ++ m | m <- ours]) fs || any pair (zip fs (drop 1 fs))
  where
    -- Both modules export plugin.
    ours = ["Macrame", "Macrame.Internal.Plugin"]
    pair (a, b) = a == "-fplugin" && b `elem` ours
