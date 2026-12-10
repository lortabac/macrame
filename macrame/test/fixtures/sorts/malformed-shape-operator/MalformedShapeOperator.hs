module MalformedShapeOperator where

import Macrame (Expr, Macro, Var)

data P = Var :+ Var

p :: Macro (P -> Expr)
macro p _x = 1
