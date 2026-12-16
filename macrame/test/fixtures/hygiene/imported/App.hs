-- The body read from the stored text is renamed too.
module App where

import Lib (twice)
import Macrame

f :: Int -> Int
f y = expand twice (y * 2)
