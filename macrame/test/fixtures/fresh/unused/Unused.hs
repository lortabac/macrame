-- Fresh lists that nothing uses.
module Unused where

import Macrame

inWhere :: Macro ([Ty] -> Expr)
macro inWhere tys = 1
  where xs = freshLocals tys

inLet :: Macro ([[Ty]] -> Expr)
macro inLet tyss = each [ 1 | tys <- tyss, let xs = freshLocals tys ]

silent :: Macro ([Ty] -> Expr)
macro silent tys = 1
  where _xs = freshLocals tys
