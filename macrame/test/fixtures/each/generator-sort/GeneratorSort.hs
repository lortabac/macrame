-- The list of a generator must have a list sort: one macro per case.
module GeneratorSort where

import Macrame

one :: Macro Expr
macro one = 1

ofVariable :: Macro (Expr -> Expr)
macro ofVariable x = each [ y | y <- x ]

ofUse :: Macro Expr
macro ofUse = each [ y | y <- expand one ]

ofTuple :: Macro Expr
macro ofTuple = each [ y | y <- (1, 2) ]

ofName :: Macro Expr
macro ofName = each [ y | y <- things ]
