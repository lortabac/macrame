-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A macro of this module, passed by name to another module's macro.
module App where

import Lib (applyTo)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

f :: Int -> Int
f sum = expand applyTo sumOf [1, 2]
