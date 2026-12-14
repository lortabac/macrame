module A (P (..), f, y) where

import B (x)
import Macrame (Expr)

data P = P Expr Expr

f :: Int
f = 1

y :: (Int, Int)
y = x
