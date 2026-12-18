{-# LANGUAGE NamedFieldPuns #-}

-- The variable of a pun is a name like any other.
module Pun where

import Macrame
import Other qualified

x :: Int
x = 1

mkR :: Macro Expr
macro mkR = Other.R {Other.x}

f :: Int -> Other.R
f x = expand mkR
