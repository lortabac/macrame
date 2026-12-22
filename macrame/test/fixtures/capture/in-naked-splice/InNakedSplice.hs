{-# LANGUAGE TemplateHaskell #-}
-- A naked top-level splice: the local sum captures sum.
module InNakedSplice where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

pure (let sum = length in const [] (expand sumOf [1 :: Int, 2]))
