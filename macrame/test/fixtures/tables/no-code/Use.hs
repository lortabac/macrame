-- Lib is compiled without code generation in the same session: its
-- table is kept in memory. The import serves only macros: marking it
-- used is a later task.
module Use (x) where

import Lib (swap)

x :: (Int, Int)
x = expand swap (1, 2)
