-- freshLocals on variables that are not lists.
module OperandSort where

import Macrame

m1 :: Macro (Expr -> Expr)
macro m1 e = 1
  where xs = freshLocals e

m2 :: Macro (Con -> Expr)
macro m2 T = 1
  where xs = freshLocals T

m3 :: Macro (a -> Expr)
macro m3 v = 1
  where xs = freshLocals v

m4 :: Macro ([Ty] -> Expr)
macro m4 tys = each [ 1 | ty <- tys, let xs = freshLocals ty ]
