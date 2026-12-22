-- B's macro takes a P, which B sees through a SOURCE import of this
-- module. Here P has a field type not in scope: the use is held, and GHC
-- reports only the name.
module A (P (..), f, y, z) where

import B (x, pair)
import Macrame (Expr)

data P = P Feild Expr

f :: Int
f = 1

y :: (Int, Int)
y = x

z :: (Int, Int)
z = expand pair (P 3 4)
