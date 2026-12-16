{-# LANGUAGE TemplateHaskellQuotes #-}
-- A where group scopes over every guard and body of its equation or
-- case alternative. The user's own small is not captured.
module WhereBlock where

import Macrame

sign :: Macro (Var -> Decls)
macro sign f = [d|
    f :: Int -> String
    f n
      | n < zero = "negative"
      | Just z <- isZero n, z = "zero"
      | let big = 100, n > big = "big"
      | otherwise = "positive"
      where
        zero = 0
        isZero m = Just (m == zero)
  |]

expand sign signOf

classify :: Macro (Expr -> Expr)
macro classify x = case x of
  n | n < small -> "small"
    | otherwise -> "other"
    where
      small = 10 :: Int

kind :: Int -> String
kind small = expand classify (small + 1)
