-- Reads H's table without importing H. The import serves only the
-- macro: marking it used is a later task.
module U (u) where

import L (pub)

u :: Int
u = expand pub 1
