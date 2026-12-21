{-# LANGUAGE TemplateHaskell #-}

-- A local inside an expression splice captures a name of the body.
module InNestedSplice where

import Language.Haskell.TH (integerL, litE)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

f :: Integer
f = $(let sum = length in litE (integerL (toInteger (expand sumOf [1 :: Int, 2]))))
