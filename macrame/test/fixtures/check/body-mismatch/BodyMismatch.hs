-- Bodies that don't have the sort of their macro's result.
module BodyMismatch where

import Macrame

data RecordDesc = Record Con [Field]

data Other = Sum Con [Expr]

user :: Macro RecordDesc
macro user = 1

pair :: Macro (Expr, Expr)
macro pair = (1, 2, 3)

fld :: Macro Field
macro fld = [1]

k2 :: Macro (Macro Expr)
macro k2 = 1

other :: Macro RecordDesc
macro other = Sum T []

m :: Macro (Expr -> [Expr])
macro m x = 1 : x
