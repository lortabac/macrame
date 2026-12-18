-- A constructor used only as a tag, and a signature names its type.
module App (x) where

import Macrame (Expr, Macro)

data Pair = Pair Expr Expr

first :: Macro (Pair -> Expr)
macro first (Pair a _) = a

x :: Int
x = expand first (Pair 1 2)
