module A (P (..), f, y, w) where

import B (x, pair)
import Macrame (Expr, Macro)

data P = P Expr Expr

f :: Int
f = 1

y :: (Int, Int)
y = x

q :: Macro (Expr -> Expr)
macro q v = expand pair (P v v)

w :: (Int, Int)
w = expand q 5
