module Lib (sumOf) where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs
