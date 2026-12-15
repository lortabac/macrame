-- Head variables of sorts a name expression can't use.
module OperandSort where

import Macrame

o1 :: Macro (Expr -> Var)
macro o1 e = p
  where p = "a" ++ e

o2 :: Macro (Macro (Expr -> Expr) -> Var)
macro o2 m = p
  where p = capitalize m

o3 :: Macro (a -> Var)
macro o3 v = p
  where p = v
