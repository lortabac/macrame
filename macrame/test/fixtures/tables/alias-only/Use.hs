module Use (x) where

import Aliases (myswap)

x :: (Int, Int)
x = expand myswap (1, 2)
