{-# LANGUAGE TemplateHaskell #-}
-- An expression splice in an instance method: the group checks it.
module InInstanceSplice where

import Language.Haskell.TH
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

class C a where c :: a -> Integer
instance C Int where c _ = $(let sum = length in litE (integerL (toInteger (expand sumOf [1 :: Int]))))
