-- | Compare what a session reported with a fixture's golden file.
module Spec.Golden
  ( -- * Types
    Outcome (..),

    -- * Operations
    judge,
    check,
    goldenLines,
  )
where

import Data.List (intercalate)
import Spec.Diff (DiffLine (..), diff)
import Spec.Fixture (Fixture (..))
import Spec.Session (Captured (..), SessionError)
import System.Directory (doesFileExist)
import System.IO (IOMode (..), hGetContents', hPutStr, hSetEncoding, utf8, withFile)

-- | The result of one fixture.
data Outcome
  = -- | Output and golden agree.
    Pass
  | -- | The golden was written by @--accept@.
    Accepted
  | -- | No golden, and no @--accept@.
    Missing
  | -- | Output and golden differ: golden lines removed, output lines added.
    Mismatch [DiffLine]
  | -- | The session didn't run to the end.
    Failed SessionError

-- | Compare expected lines with actual ones.
judge :: [String] -> [String] -> Outcome
judge expected actual
  | expected == actual = Pass
  | otherwise = Mismatch (diff expected actual)

-- | The lines a golden holds for a session. See Note [Fixture layout]
-- in "Spec.Fixture".
goldenLines :: Captured -> [String]
goldenLines c =
  intercalate [""] (map lines c.diagnostics ++ [out | not (null out)])
  where
    out = concatMap lines c.output

-- | Check a fixture's output against its golden. With @accept@, write
-- the golden instead, but only if it is missing or differs, so a git
-- diff afterwards shows only the goldens that moved.
check :: Bool -> Fixture -> Captured -> IO Outcome
check accept fixture captured = do
  let actual = goldenLines captured
  exists <- doesFileExist fixture.golden
  expected <- if exists then Just . lines <$> readUtf8 fixture.golden else pure Nothing
  case (expected, accept) of
    (Just e, _) | e == actual -> pure Pass
    (Nothing, False) -> pure Missing
    (Just e, False) -> pure (judge e actual)
    (_, True) -> do
      writeUtf8 fixture.golden (unlines actual)
      pure Accepted

readUtf8 :: FilePath -> IO String
readUtf8 f = withFile f ReadMode $ \h -> hSetEncoding h utf8 >> hGetContents' h

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 f s = withFile f WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h s
