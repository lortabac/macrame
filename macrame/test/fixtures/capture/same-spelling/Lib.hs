module Lib (plusTotal) where

import Macrame

-- No total in scope here.
plusTotal :: Macro (Expr -> Expr)
macro plusTotal e = total + e
