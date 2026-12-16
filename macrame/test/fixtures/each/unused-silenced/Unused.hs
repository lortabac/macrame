-- Loop variables and placeholders of loops that nothing after them
-- uses. A name that starts with _ is never reported.
module Unused where

import Macrame

variable :: Macro ([Expr] -> Expr)
macro variable xs = each [ 1 | x <- xs ]

placeholder :: Macro ([Var] -> Expr)
macro placeholder vs = each [ v | v <- vs, let p = "x" ]

underscore :: Macro ([Expr] -> Expr)
macro underscore xs = each [ 1 | _x <- xs ]

a :: [Int]
a = expand variable [1, 2]

b :: Int -> [Int]
b one = expand placeholder [one]

c :: [Int]
c = expand underscore [3]
