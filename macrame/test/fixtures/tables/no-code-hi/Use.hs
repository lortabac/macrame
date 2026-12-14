-- Lib was checked without code generation by an earlier run of the
-- compiler, with its interface file written: the file has no table.
module Use (x) where

import Lib (swap)

x :: (Int, Int)
x = expand swap (1, 2)
