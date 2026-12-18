module Lib (Pair (..), addBoth) where

import Macrame

data Pair = Pair Expr Expr

addBoth :: Macro (Pair -> Expr)
macro addBoth (Pair x y) = x + y
