-- Lib is compiled without code generation, so it has no table.
module Use (x) where

import Lib (swap)

x :: (Int, Int)
x = expand swap (1, 2)
