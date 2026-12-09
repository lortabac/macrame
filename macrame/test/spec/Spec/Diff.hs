-- | A line diff for golden files. Files are small, so a plain LCS table
-- is enough and no external tool is needed.
module Spec.Diff
  ( -- * Types
    DiffLine (..),

    -- * Operations
    diff,
    render,
  )
where

import Data.Map.Lazy qualified as Map

-- | One line of a diff.
data DiffLine
  = Same String
  | -- | Only in the expected lines.
    Removed String
  | -- | Only in the actual lines.
    Added String
  deriving (Eq, Show)

-- | Diff the expected lines against the actual ones.
diff :: [String] -> [String] -> [DiffLine]
diff old new = go 0 0
  where
    n = length old
    m = length new
    oldAt = (Map.fromList (zip [0 ..] old) Map.!)
    newAt = (Map.fromList (zip [0 ..] new) Map.!)
    -- lcs (i, j): length of the LCS of the suffixes from i and j.
    -- A lazy map, so each cell is computed once.
    table = Map.fromList [((i, j), cell i j) | i <- [0 .. n], j <- [0 .. m]]
    lcs :: (Int, Int) -> Int
    lcs = (table Map.!)
    cell i j
      | i == n || j == m = 0
      | oldAt i == newAt j = 1 + lcs (i + 1, j + 1)
      | otherwise = max (lcs (i + 1, j)) (lcs (i, j + 1))
    go i j
      | i == n = map Added (drop j new)
      | j == m = map Removed (drop i old)
      | oldAt i == newAt j = Same (oldAt i) : go (i + 1) (j + 1)
      | lcs (i + 1, j) >= lcs (i, j + 1) = Removed (oldAt i) : go (i + 1) j
      | otherwise = Added (newAt j) : go i (j + 1)

-- | Show a diff with @-@, @+@ and space prefixes.
render :: [DiffLine] -> [String]
render = map line
  where
    line (Same s) = "  " ++ s
    line (Removed s) = "- " ++ s
    line (Added s) = "+ " ++ s
