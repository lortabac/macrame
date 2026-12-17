{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NoFieldSelectors #-}

-- A field and a function of the same name.
module Lib (getTotal, mkC, mkD) where

import Macrame (Expr, Macro)

data C = C {total :: Int}

total :: C -> Int
total (C n) = n

data D = D {amount :: Int}

amount :: Int
amount = 5

getTotal :: Macro (Expr -> Expr)
macro getTotal c = total c

mkC :: Macro (Expr -> Expr)
macro mkC n = C {total = n}

-- The pun means the function amount.
mkD :: Macro Expr
macro mkD = D {amount}
