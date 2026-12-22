module A (P (..), f, y, z) where

import B (x, pair)
import Macrame (Expr)

data P = P Expr Expr

f :: Int
f = 1

y :: (Int, Int)
y = x

z :: (Int, Int)
z = expand pair (P 3 4)
