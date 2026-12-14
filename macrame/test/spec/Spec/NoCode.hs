-- | Tests of the tables kept for modules without code generation.
module Spec.NoCode
  ( -- * Tests
    noCodeTests,
  )
where

import Data.List (isInfixOf, sort)
import GHC.Driver.Plugins (Plugin)
import GHC.Fingerprint (fingerprintString)
import GHC.Plugins (Serialized (..))
import GHC.Types.Annotations (Annotation (..))
import GHC.Unit.Module
  ( Module,
    mkModule,
    mkModuleName,
    moduleName,
    moduleNameString,
    stringToUnit,
  )
import Macrame (plugin)
import Macrame.Internal.Load (forgetAll)
import Macrame.Internal.NoCode
  ( Kept (..),
    SourceHash (..),
    forgetTables,
    keepTable,
    keptModules,
    keptTable,
  )
import Macrame.Internal.Table (annotation, pack, packedBytes, unpack)
import Spec.Fixture (Fixture (..), loadFixture)
import Spec.Plugins (skipping)
import Spec.Session
  ( Captured (..),
    SessionError,
    Toolchain (..),
    compileWith,
    showSessionError,
  )
import Spec.Table (Copy (..), empty, inCopy, sample)
import Spec.Test (Test (..), Verdict (..))
import System.Directory (removePathForcibly)
import System.FilePath ((</>))

-- | All tests of kept tables. Each test that compiles forgets every
-- table first, as a new process would, and not between its own builds.
noCodeTests :: Toolchain -> FilePath -> FilePath -> [Test]
noCodeTests tc root buildRoot =
  [ pureTest "no code: pack and unpack" $
      unpack (pack sample) == Just sample && unpack (pack empty) == Just empty,
    pureTest "no code: packed bytes are the annotation's" $
      all sameBytes [sample, empty],
    Test "no code: the store" $ do
      forgetAll
      keepTable modA hashA sample
      first <- keptTable modA hashA
      otherHash <- keptTable modA hashB
      otherModule <- keptTable modB hashA
      keepTable modA hashA empty
      second <- keptTable modA hashA
      forgetTables
      gone <- keptTable modA hashA
      keepTable modA hashA sample
      third <- keptTable modA hashA
      forgetAll
      let gens = map (.generation) <$> sequence [first, second, third]
      pure $ case (first, otherHash, otherModule, second, gone, gens) of
        (Just k1, Nothing, Nothing, Just k2, Nothing, Just [g1, g2, g3])
          | unpack k1.table == Just sample,
            unpack k2.table == Just empty,
            g1 /= g2,
            g3 `notElem` [g1, g2] ->
              Passed
        _ -> FailedWith "unexpected store contents",
    Test "no code: a normal build keeps nothing" $ do
      forgetAll
      r1 <- fixture plugin "tables/helper" "nocode-normal-1" []
      withCode <- keptNames
      r2 <- fixture plugin "tables/helper" "nocode-normal-2" ["-fno-code"]
      without <- keptNames
      forgetAll
      pure $ case (compiled r1, compiled r2) of
        (Passed, Passed)
          | not (null withCode) -> FailedWith ("kept with code: " ++ unwords withCode)
          | without /= ["Lib", "Use"] -> FailedWith ("kept: " ++ unwords without)
          | otherwise -> Passed
        (Passed, failed) -> failed
        (failed, _) -> failed,
    Test "no code: a module imported with TemplateHaskell keeps no table" $ do
      forgetAll
      r <- fixture plugin "tables/no-code-th" "nocode-th" []
      kept <- keptNames
      forgetAll
      pure $ case compiled r of
        Passed
          | kept == ["Lib", "Plain", "Use"] -> Passed
          | otherwise -> FailedWith ("kept: " ++ unwords kept)
        failed -> failed,
    Test "no code: a stale entry is not used" $ do
      forgetAll
      r1 <- fixture plugin "tables/imported" "nocode-stale-1" ["-fno-code"]
      r2 <- fixture noPlugin "tables/no-plugin" "nocode-stale-2" ["-fno-code"]
      forgetAll
      pure $ case (compiled r1, r2) of
        (Passed, Right c)
          | any (noTable "fake") c.diagnostics -> Passed
          | otherwise -> FailedWith ("got: " ++ unlines c.diagnostics)
        (Passed, Left e) -> FailedWith ("session failed: " ++ showSessionError e)
        (failed, _) -> failed,
    Test "no code: same source, other flags" $ do
      forgetAll
      copy "tables/no-code" "nocode-flags" [("Lib.hs", cppLib)] $ \cp -> do
        r1 <- cp.build plugin []
        r2 <- cp.build plugin ["-DOTHER"]
        forgetAll
        pure $ case (dumped "x = (2, 1)" r1, dumped "x = (1, 2)" r2) of
          (Passed, v) -> v
          (failed, _) -> failed,
    Test "no code: an edited body, same process" $ do
      forgetAll
      copy "tables/helper" "nocode-edit" [] $ \cp -> do
        _ <- cp.build plugin ["-fno-code"]
        cp.edit "Lib.hs" "x + 1" "x + 2"
        r <- cp.build plugin ["-fno-code"]
        forgetAll
        pure (dumped "v = ((40 + 2) + 2)" r),
    -- The flag is new in 9.14: on older GHCs the test is skipped.
    Test "no code: an interface with no source hash" $
      if not (atLeast [9, 14])
        then pure Passed
        else do
          forgetAll
          copy "tables/no-code" "nocode-no-hash" [] $ \cp -> do
            r <- cp.build plugin ["-fno-write-if-self-recomp"]
            forgetAll
            pure (dumped "x = (2, 1)" r),
    -- The same with the 9.14 flag: the hash comes from the module graph.
    Test "no code: an edited body, no source hash" $
      if not (atLeast [9, 14])
        then pure Passed
        else do
          forgetAll
          copy "tables/helper" "nocode-edit-no-hash" [] $ \cp -> do
            _ <- cp.build plugin ["-fno-code", "-fno-write-if-self-recomp"]
            cp.edit "Lib.hs" "x + 1" "x + 2"
            r <- cp.build plugin ["-fno-code", "-fno-write-if-self-recomp"]
            forgetAll
            pure (dumped "v = ((40 + 2) + 2)" r),
    Test "no code: a missing table is not cached" $ do
      forgetAll
      copy "tables/no-plugin" "nocode-missing" [("Lib.hs", switchedLib)] $ \cp -> do
        r1 <- cp.build noPlugin ["-fno-code", "-DNO_PLUGIN"]
        r2 <- cp.build plugin ["-fno-code"]
        forgetAll
        pure $ case (r1, compiled r2) of
          (Right c, v)
            | any (noTable "fake") c.diagnostics -> v
            | otherwise -> FailedWith ("first build: " ++ unlines c.diagnostics)
          (Left e, _) -> FailedWith ("session failed: " ++ showSessionError e)
  ]
  where
    pureTest n ok = Test n (pure (if ok then Passed else FailedWith ("not so: " ++ n)))
    copy = inCopy tc root buildRoot
    -- Whether this GHC's major version is at least the one given.
    atLeast v = map read (words (map dot tc.ghcMajor)) >= (v :: [Int])
    dot c = if c == '.' then ' ' else c
    noPlugin = skipping (mkModuleName "Lib") plugin
    sameBytes s = case ann_value (annotation modA s) of
      Serialized _ bs -> bs == packedBytes (pack s)
    hashA = SourceHash (fingerprintString "a")
    hashB = SourceHash (fingerprintString "b")
    keptNames = sort . map (moduleNameString . moduleName) <$> keptModules
    noTable n d =
      ("'" ++ n ++ "' is a macro of module 'Lib', but 'Lib' has no macro table")
        `isInfixOf` d
    -- Compile a fixture with a plugin and extra flags.
    fixture ::
      Plugin -> String -> String -> [String] -> IO (Either SessionError Captured)
    fixture p name sub extra = do
      f <- loadFixture tc.ghcMajor root name
      let buildDir = buildRoot </> sub
      r <- compileWith p tc f.dir buildDir (f.flags ++ extra) f.modules
      removePathForcibly buildDir
      pure r
    -- A session that must have compiled every module with no message.
    compiled r = case r of
      Left e -> FailedWith ("session failed: " ++ showSessionError e)
      Right c
        | not c.allCompiled -> FailedWith ("build failed: " ++ unlines c.diagnostics)
        | not (null c.diagnostics) -> FailedWith ("reported: " ++ unlines c.diagnostics)
        | otherwise -> Passed
    -- A session that compiled, and whose dump has a line.
    dumped l r = case compiled r of
      Passed
        | any (l `isInfixOf`) (either (const []) (.output) r) -> Passed
        | otherwise -> FailedWith ("no " ++ show l ++ " in the dump")
      failed -> failed

modA, modB :: Module
modA = mkModule (stringToUnit "test") (mkModuleName "StoreA")
modB = mkModule (stringToUnit "test") (mkModuleName "StoreB")

-- | Lib of tables/no-code, with its clause under CPP.
cppLib :: String
cppLib =
  unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Lib (swap) where",
      "import Macrame (Expr, Macro)",
      "swap :: Macro ((Expr, Expr) -> Expr)",
      "#ifdef OTHER",
      "macro swap (a, b) = (a, b)",
      "#else",
      "macro swap (a, b) = (b, a)",
      "#endif"
    ]

-- | Lib of tables/no-plugin, with a macro unless NO_PLUGIN is set. The
-- same source works with and without the plugin.
switchedLib :: String
switchedLib =
  unlines
    [ "{-# LANGUAGE CPP #-}",
      "module Lib (fake) where",
      "import Macrame (Expr, Macro)",
      "fake :: Macro (Expr -> Expr)",
      "#ifdef NO_PLUGIN",
      "fake = undefined",
      "#else",
      "macro fake x = x",
      "#endif"
    ]
