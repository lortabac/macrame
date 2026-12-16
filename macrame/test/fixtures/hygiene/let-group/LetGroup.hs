-- A let group is recursive: signatures, pragmas, fixities and every
-- binding see all its names.
module LetGroup where

import Macrame

group :: Macro (Expr -> Expr)
macro group x =
  let evens :: Int -> Bool
      evens 0 = True
      evens n = odds (n - 1)
      odds 0 = False
      odds n = evens (n - 1)
      {-# INLINE (+++) #-}
      infixl 6 +++
      l +++ r = l + r
      (p, q) = (x, x)
   in evens (p +++ q)

odds :: Int -> Bool
odds = odd

f :: Int -> Bool
f evens = expand group (if odds evens then 1 else evens)
