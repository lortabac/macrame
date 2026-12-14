-- The import serves only the macro: marking it used is a later task.
module Use (y) where

import Lib (dup)

y :: (Int, Int)
y = expand dup 1
