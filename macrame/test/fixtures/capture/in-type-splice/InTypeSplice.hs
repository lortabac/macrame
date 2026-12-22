{-# LANGUAGE TemplateHaskell #-}
-- A type splice nested in a declaration: the group checks it.
module InTypeSplice where

import Language.Haskell.TH
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

pure []

g :: $(let sum = length in const [t| Int |] (expand sumOf [1 :: Int])) -> Int
g x = x
