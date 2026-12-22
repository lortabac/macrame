{-# LANGUAGE TemplateHaskell #-}
-- A pattern splice nested in a declaration: the group checks it.
module InPatternSplice where

import Language.Haskell.TH
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

pure []

h :: Int -> Int
h $(let sum = length in const [p| y |] (expand sumOf [1 :: Int])) = y
