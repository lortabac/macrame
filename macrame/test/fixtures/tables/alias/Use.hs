module Use (x) where

import Lib (alias)

x :: (Int, Int)
x = expand alias (1, 2)
