{-# LANGUAGE TemplateHaskell #-}
-- The local comes from an argument of another use, in a top-level splice.
module LamInSplice where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

lam :: Macro (Var -> Expr -> Expr)
macro lam v e = \v -> e

pure (const [] ((expand lam sum (expand sumOf [1 :: Int, 2])) length))
