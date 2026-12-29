-- A fresh list in a name expression.
module InNameExpression where

import Macrame

m1 :: Macro ([Ty] -> Expr)
macro m1 tys = 1
  where
    xs = freshLocals tys
    n = "a" ++ xs

m2 :: Macro ([Ty] -> Expr)
macro m2 tys = 1
  where
    xs = freshLocals tys
    ys = xs

m3 :: Macro ([Ty] -> Expr)
macro m3 tys = 1
  where
    xs = freshLocals tys
    n = capitalize xs

m4 :: Macro ([Ty] -> Expr)
macro m4 tys = 1
  where
    xs = freshLocals tys
    n = show xs

-- From a loop's let.
m5 :: Macro ([Ty] -> Expr)
macro m5 tys = each [ 1 | _ty <- tys, let n = "a" ++ xs ]
  where xs = freshLocals tys
