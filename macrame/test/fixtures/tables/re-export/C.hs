-- Uses a macro of A that only B brings in. The import serves only the
-- macro: marking it used is a later task.
module C (c) where

import B (swap)

c :: (Char, Int)
c = expand swap (1 :: Int, 'c')
