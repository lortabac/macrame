-- A macro that reaches B only through a SOURCE import: A is not
-- compiled yet, so it has no table.
module B (x) where

import {-# SOURCE #-} A (swap)

x :: (Int, Int)
x = expand swap (1, 2)
