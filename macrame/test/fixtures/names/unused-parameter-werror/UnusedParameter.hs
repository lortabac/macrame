-- Head variables and placeholders that their clause doesn't use.
module UnusedParameter where

import Macrame

used :: Macro (Expr -> Var -> Var)
macro used a b = p
  where p = "get" ++ capitalize b

silent :: Macro (Expr -> Expr)
macro silent _a = 1

eq :: Macro (Expr -> Expr -> Expr)
macro eq x x = 1
macro eq _ _ = 2

places :: Macro (Var -> Var)
macro places v = q
  where
    p = "a"
    _p = "b"
    q = r ++ v
    r = "c"

upper :: Macro (Con -> Expr)
macro upper T = 1

upperSilent :: Macro (Con -> Expr)
macro upperSilent _t = 1
