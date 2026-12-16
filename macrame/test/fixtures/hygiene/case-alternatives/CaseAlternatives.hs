{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE ViewPatterns #-}

-- Binders of case, \case, \cases, guards, multi-way if, as-patterns
-- and view patterns. A pattern sees the binders on its left.
module CaseAlternatives where

import Macrame

alternatives :: Macro (Expr -> Expr)
macro alternatives x = case x of
  whole@(k, v) | Just w <- lookup k [(1, v)] -> whole == (w, v)
  _ -> False

lambdaCase :: Macro (Expr -> Expr)
macro lambdaCase x = (\case Just y -> y; Nothing -> 0) x

lambdaCases :: Macro (Expr -> Expr)
macro lambdaCases x = (\cases p q | p > q -> p; p _ -> p) x x

multiWay :: Macro (Expr -> Expr)
macro multiWay x = (\n -> if | n > 0, let m = n -> m | otherwise -> 0) x

view :: Macro (Expr -> Expr)
macro view x = (\case (f, f -> 4) -> True; _ -> False) x

shadow :: Macro (Expr -> Expr)
macro shadow x = (\y -> \y -> y) () x

a :: (Int, Int) -> Bool
a whole = expand alternatives whole

b :: Maybe Int -> Int
b y = expand lambdaCase y

c :: Int -> Int
c p = expand lambdaCases p

d :: Int -> Int
d m = expand multiWay m

e :: (Int -> Int, Int) -> Bool
e f = expand view f

h :: Int -> Int
h y = expand shadow y
