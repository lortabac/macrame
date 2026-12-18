module Definer where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

f :: Int -> Int
f sum = expand sumOf [1, 2]

-- A where binder captures it too.
g :: Int
g = expand sumOf [1, 2]
  where
    sum = const (0 :: Int)
