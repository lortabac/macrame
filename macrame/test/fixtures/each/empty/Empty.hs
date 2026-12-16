{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Every form over an empty list: no copies.
module Empty where

import Macrame

data Color = Red | Green

none :: Macro ([Expr] -> Expr)
macro none xs = each [ x | x <- xs ]

fallback :: Macro ([Con] -> Decls)
macro fallback cons = [d|
    pick :: Color -> Int
    each pick C | C <- cons = 1
    pick _ = 0
  |]

alternatives :: Macro ([Con] -> Expr)
macro alternatives cons = \case
  Each C | C <- cons -> 1
  _ -> 0 :: Int

signatures :: Macro ([Var] -> Decls)
macro signatures vs = [d|
    each [ v :: Int | v <- vs ]
    each v | v <- vs = 0
  |]

a :: [Int]
a = expand none []

expand fallback []

b :: Color -> Int
b = expand alternatives []

expand signatures []
