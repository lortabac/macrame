-- A fresh name in the argument of a use is never a captured name.
module CaptureFree where

import Macrame

data P = P Int Int

sumOf :: Macro (Expr -> Expr)
macro sumOf e = sum [e]

sums :: Macro (Con -> [Ty] -> Expr)
macro sums C tys = \(C (Spread xs)) -> each [ expand sumOf x | x <- xs ]
  where xs = freshLocals tys

useSums :: P -> [Int]
useSums = expand sums P [Int, Int]
