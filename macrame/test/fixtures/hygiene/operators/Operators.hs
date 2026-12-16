-- A local operator gets a fresh name too. The user's operator of the
-- same spelling is not captured.
module Operators where

import Macrame

op :: Macro (Expr -> Expr)
macro op x = let l <+> r = l - r in x <+> 1

(<+>) :: Int -> Int -> Int
(<+>) = (+)

a :: Int
a = expand op (1 <+> 2)
