{-# LANGUAGE TemplateHaskell #-}

-- The use is in a later group than the clause.
module LaterGroup where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

$(pure [])

f :: Int -> Int
f sum = expand sumOf [1, 2]
