-- An unused head variable is reported even when the body has an error.
module UnusedWithBodyError where

import Macrame

bad :: Macro (Expr -> Expr -> Expr)
macro bad a b = expand nope b
