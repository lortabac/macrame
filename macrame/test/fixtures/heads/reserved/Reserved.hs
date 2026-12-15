-- Loop words in heads. The last clause is an ordinary constructor
-- test and gives nothing.
module Reserved where

import Macrame (Con, Expr, Macro, Ty, Var, (:::))

data Desc = Record Con

data Meta = Opt

m1 :: Macro (Expr -> Expr)
macro m1 each = 1

m2 :: Macro (Expr -> Expr)
macro m2 spread = 1

m3 :: Macro (Con -> Expr)
macro m3 Each = 1

m4 :: Macro (Con -> Expr)
macro m4 (Each x) = 1

m5 :: Macro (Desc -> Expr)
macro m5 (Each x) = 1

m6 :: Macro (Expr -> Expr)
macro m6 (x :@ Spread) = 1

m7 :: Macro (Expr -> Expr)
macro m7 (Spread x) = 1

m8 :: Macro (Var -> Expr)
macro m8 Each = 1

m9 :: Macro (Var ::: Ty -> Expr)
macro m9 (p :: each) = 1

macro each x = 1

m10 :: Macro (Expr -> Expr)
macro m10 (L.Each _x) = 1
macro m10 _ = 2
