-- Errors of the name bindings of a loop, at an expansion: the chain and
-- the quoted line.
module NameErrors where

import Macrame

prefixed :: Macro ([Var] -> Expr)
macro prefixed vs = each [ short | v <- vs, let short = show (dropPrefix "get" v) ]

badName :: Macro ([Var] -> Expr)
macro badName vs = each [ \name -> name | v <- vs, let name = "-" ++ v ]

a :: [String]
a = expand prefixed [getX, setY]

b :: [Int -> Int]
b = expand badName [x]
