module MalformedShapeParameters where

import Macrame (Expr, Macro)

data P a = P a

maybe' :: Macro (Maybe Expr -> Expr)
macro maybe' _x = 1

local :: Macro (P Expr -> Expr)
macro local _x = 1
