-- Local is not a sort a signature can name.
module LocalInSignature where

import Macrame

m :: Macro (Local -> Expr)
macro m _x = 1

ms :: Macro ([Local] -> Expr)
macro ms _xs = 1
