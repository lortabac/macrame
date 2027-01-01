-- A GHC error in generated code can show a fresh name: one of a fresh
-- list, or a renamed local binder.
module GhcError where

import Macrame

data P = P Int Bool

negated :: Macro ([Ty] -> Expr)
macro negated tys = \(P (Spread xs)) -> each [ not x | x <- xs ]
  where xs = freshLocals tys

useNegated :: P -> [Bool]
useNegated = expand negated [Int, Bool]

local :: Macro Expr
macro local = \y -> not y

useLocal :: Int -> Bool
useLocal = expand local
