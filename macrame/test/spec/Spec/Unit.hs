-- | Unit tests of the runner itself, and of the plugin injection.
module Spec.Unit
  ( -- * Types
    Test (..),
    Verdict (..),

    -- * Tests
    tests,
  )
where

import Spec.Diff (DiffLine (..), diff)
import Spec.Fixture (Fixture (..), loadFixture)
import Spec.Golden (Outcome (..), judge)
import Spec.Session (Captured (..), Toolchain (..), compile, showSessionError)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))

-- | The result of a test.
data Verdict
  = Passed
  | -- | What went wrong.
    FailedWith String

-- | A named check.
data Test = Test
  { name :: String,
    run :: IO Verdict
  }

-- | All unit tests.
tests ::
  Toolchain ->
  -- | Fixture root.
  FilePath ->
  -- | A fresh directory the tests can build in.
  FilePath ->
  [Test]
tests tc root buildRoot =
  [ pureTest "diff: equal" $
      diff ["a", "b"] ["a", "b"] == [Same "a", Same "b"],
    pureTest "diff: added line" $
      diff ["a"] ["a", "b"] == [Same "a", Added "b"],
    pureTest "diff: changed line" $
      diff ["a", "b", "c"] ["a", "x", "c"]
        == [Same "a", Removed "b", Added "x", Same "c"],
    pureTest "judge: wrong golden" $ case judge ["a"] ["b"] of
      Mismatch d -> Removed "a" `elem` d && Added "b" `elem` d
      _ -> False,
    pureTest "judge: equal golden" $ case judge ["a"] ["a"] of
      Pass -> True
      _ -> False,
    Test "static plugin runs once per module" $
      withEmpty "static-plugin" [] $ \f c ->
        if c.parsedModules == length f.modules
          then Passed
          else
            FailedWith
              ( "parsedResultAction ran "
                  ++ show c.parsedModules
                  ++ " times for "
                  ++ show (length f.modules)
                  ++ " modules"
              ),
    Test "plugin options reach the plugin" $
      withEmpty "plugin-options" ["-fplugin-opt=Macrame:x"] $ \_ c ->
        if c.pluginOptions == ["x"]
          then Passed
          else FailedWith ("plugin got " ++ show c.pluginOptions)
  ]
  where
    pureTest n ok = Test n (pure (if ok then Passed else FailedWith "failed"))
    -- Compile smoke/empty with extra flags and look at the result.
    withEmpty sub extra k = do
      f <- loadFixture tc.ghcMajor root "smoke/empty"
      let buildDir = buildRoot </> sub
      r <- compile tc f.dir buildDir (f.flags ++ extra) f.modules
      removePathForcibly buildDir
      pure $ case r of
        Left e -> FailedWith ("session failed: " ++ showSessionError e)
        Right c -> k f c
