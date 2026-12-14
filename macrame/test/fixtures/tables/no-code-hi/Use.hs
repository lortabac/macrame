-- Lib is compiled without code generation in an earlier session, with
-- its interface file written: the file has no table.
module Use (x) where

import Lib (swap)

x :: (Int, Int)
x = expand swap (1, 2)
