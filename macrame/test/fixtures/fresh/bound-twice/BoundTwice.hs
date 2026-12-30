-- A fresh list with the name of something in scope.
module BoundTwice where

import Macrame

-- A head variable.
m1 :: Macro ([Ty] -> Expr)
macro m1 tys = 1
  where tys = freshLocals tys

-- A placeholder.
m2 :: Macro ([Ty] -> Expr)
macro m2 tys = 1
  where
    xs = "a"
    xs = freshLocals tys

m3 :: Macro ([Ty] -> Expr)
macro m3 tys = 1
  where
    xs = freshLocals tys
    xs = "a"

-- Another fresh list.
m4 :: Macro ([Ty] -> Expr)
macro m4 tys = 1
  where
    xs = freshLocals tys
    xs = freshLocals tys

-- A loop variable.
m5 :: Macro ([Ty] -> Expr)
macro m5 tys = each [ 1 | ty <- tys, let ty = freshLocals tys ]
  where _ys = "a"

-- A fresh list of the where part, in a loop's let.
m6 :: Macro ([Ty] -> Expr)
macro m6 tys = each [ 1 | _ty <- tys, let xs = freshLocals tys ]
  where xs = freshLocals tys

-- One error: the use of xs adds none.
m7 :: Macro ([Ty] -> Expr)
macro m7 tys = 1
  where
    xs = freshLocals tys
    xs = "a"
    n = "b" ++ xs
