{-# LANGUAGE TemplateHaskell #-}
-- A nested splice in a later segment than the macro, and a capture
-- outside any splice in the same group.
module InLaterSplice where

import Language.Haskell.TH (integerL, litE)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

pure []

f :: Integer
f = $(let sum = length in litE (integerL (toInteger (expand sumOf [1 :: Int, 2]))))

g :: Integer
g = let sum = 3 in expand sumOf [sum]
