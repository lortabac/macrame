-- | A line diff for golden files. Files are small, so a plain LCS table
-- over the changed middle is enough.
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

-- | Diff the expected lines against the actual ones. The common
-- prefix and suffix are cut off first, so the LCS table covers only
-- the lines in between.
diff :: [String] -> [String] -> [DiffLine]
diff old new =
  map Same (take p old)
    ++ lcsDiff (take (length old' - q) old') (take (length new' - q) new')
    ++ map Same (drop (length old' - q) old')
  where
    p = same old new
    old' = drop p old
    new' = drop p new
    q = same (reverse old') (reverse new')
    same xs ys = length (takeWhile id (zipWith (==) xs ys))

-- | A plain LCS diff.
lcsDiff :: [String] -> [String] -> [DiffLine]
lcsDiff old new = go 0 0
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

-- | Show a diff with @-@, @+@ and space prefixes: the changed lines,
-- with 'context' lines around them. A @  ...@ line stands for the
-- lines left out.
render :: [DiffLine] -> [String]
render ds = go True (zip [0 :: Int ..] ds)
  where
    changed = [i | (i, d) <- zip [0 ..] ds, not (isSame d)]
    near i = any (\c -> abs (c - i) <= context) changed
    go shown xs = case xs of
      [] -> []
      (i, d) : rest
        | near i -> line d : go True rest
        | shown -> "  ..." : go False rest
        | otherwise -> go False rest
    isSame d = case d of
      Same _ -> True
      _ -> False
    line (Same s) = "  " ++ s
    line (Removed s) = "- " ++ s
    line (Added s) = "+ " ++ s

-- | How many unchanged lines 'render' shows around a change.
context :: Int
context = 3
