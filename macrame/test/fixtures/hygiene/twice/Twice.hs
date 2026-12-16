-- The body's y gets a fresh name: it can't capture the user's y.
module Twice where

import Macrame (Expr, Macro)

twice :: Macro (Expr -> Expr)
macro twice x = let y = x in y + y

z :: Int -> Int
z y = expand twice (y + 1)
