-- A use in a where block: GHC's parser rejects it.
module UseInWhere where

import Macrame

x :: Int
x = y
  where
    y = 1
    expand nothing
