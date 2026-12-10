module SignatureArrow where

import Macrame (Expr, Macro)

parameter :: Macro ((Expr -> Expr) -> Expr)
macro parameter _x = 1

list :: Macro ([Expr -> Expr] -> Expr)
macro list _x = 1

top :: Expr -> Expr
macro top _x = 1
