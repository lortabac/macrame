module Lib (plusOne) where

import Macrame

plusOne :: Macro (Expr -> Expr)
macro plusOne e = e + 1
