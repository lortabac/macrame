module Main (main) where

import Control.Monad (unless)
import Examples.Apply (addAll, nothingToApply)
import Examples.Fields (itemFields, pointFields, sizeFields)
import System.Exit (exitFailure)

-- | Checks the values of a few uses, and names the ones that fail.
main :: IO ()
main = do
  let failed = [name | (name, ok) <- checks, not ok]
  unless (null failed) $ do
    mapM_ (putStrLn . ("failed: " ++)) failed
    exitFailure

-- | Each check, with a name to print when it fails.
checks :: [(String, Bool)]
checks =
  [ ("fieldNames, descOf", pointFields == ["x", "y"]),
    ("fieldNames, by hand", sizeFields == ["width", "height"]),
    ("fieldNames, tagged field", itemFields == ["label", "note"]),
    ("apply, all there", addAll (Just 1) (Just 2) (Just 3) == Just 6),
    ("apply, one missing", addAll (Just 1) Nothing (Just 3) == Nothing),
    ("apply, empty list", nothingToApply == Just 1)
  ]
