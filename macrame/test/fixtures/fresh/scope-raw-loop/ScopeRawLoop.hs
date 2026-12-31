-- A loop over a use of a macro whose signature is wrong can't be
-- checked, so a Spread in it is not seen: the reads of such a body are
-- not checked.
module ScopeRawLoop where

import Macrame

data P = P Int Int

bad :: Macro (Int -> [Expr])
macro bad e = [e]

next :: Macro ([Ty] -> Expr)
macro next tys = (each [ show x | x <- xs ], each [ y | y <- expand bad 1 ])
  where xs = freshLocals tys

inLoop :: Macro ([Ty] -> Expr)
macro inLoop tys =
  (each [ show x | x <- xs ], each [ \(P (Spread xs)) -> y | y <- expand bad 1 ])
  where xs = freshLocals tys
