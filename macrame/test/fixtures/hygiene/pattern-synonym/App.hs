{-# LANGUAGE PatternSynonyms #-}

module App where

import Lib

x, y :: Int
x = 10
y = 20

add :: Int -> Int -> C
add a b = C (a + b)

-- The synonym's x captures the argument x. The y of the lambda, and that
-- of the let, capture the argument y.
expand synonym Captured add x
expand inLambda InLambda y
expand inLet InLet y

-- Not captured: y is still the top-level one.
expand inExpand InExpand y
