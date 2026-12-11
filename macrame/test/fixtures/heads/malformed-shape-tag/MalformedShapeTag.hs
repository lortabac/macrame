-- Tags in heads whose type can't be a shape.
module MalformedShapeTag where

import Macrame (Decls, Expr, Macro)

data Record = Record {field :: Expr}

data Meta = Gen Decls

m1 :: Macro (Expr -> Expr)
macro m1 (x :@ Just 1) = 1

m2 :: Macro (Expr -> Expr)
macro m2 (x :@ Record) = 1

m3 :: Macro (Expr -> Expr)
macro m3 (x :@ Gen) = 1
