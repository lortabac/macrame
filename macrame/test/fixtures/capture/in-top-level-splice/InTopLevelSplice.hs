{-# LANGUAGE TemplateHaskell #-}

-- A known limit: a use inside a top-level splice is not checked for
-- capture.
module InTopLevelSplice where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$(let sum = length in pure (const [] (expand sumOf [1 :: Int, 2])))
