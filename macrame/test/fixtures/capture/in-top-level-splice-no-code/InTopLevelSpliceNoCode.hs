{-# LANGUAGE TemplateHaskell #-}

-- A local inside a top-level splice captures a name of the body,
-- without code.
module InTopLevelSpliceNoCode where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$(let sum = length in pure (const [] (expand sumOf [1 :: Int, 2])))
