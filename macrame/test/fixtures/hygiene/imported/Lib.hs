-- A macro with local binders, used in another module.
module Lib (twice) where

import Macrame

twice :: Macro (Expr -> Expr)
macro twice x = let y = x in y + y
