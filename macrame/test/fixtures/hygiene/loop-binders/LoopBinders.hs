{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Binders in a loop's template are shared by the copies. The function
-- of an equation loop in a let or where is one binder with the
-- equations written by hand.
module LoopBinders where

import Macrame

data Color = Red | Green | Blue

lambdas :: Macro ([Expr] -> Expr)
macro lambdas xs = each [ \y -> y + x | x <- xs ]

letLoop :: Macro ([Con] -> Expr)
macro letLoop cs = let each f C | C <- cs = True; f _ = False in f

whereLoop :: Macro (Var -> [Con] -> Decls)
macro whereLoop v cs = [d|
    v :: Color -> Int
    v c = g c
      where
        each g C | C <- cs = 1
        g _ = 0
  |]

alternatives :: Macro ([Con] -> Expr)
macro alternatives cs = \case
  Each (C n) | C <- cs -> n
  _ -> 0

data Box = Small Int | Large Int | Empty

a :: Int -> [Int -> Int]
a y = expand lambdas [y, 2]

b :: Color -> Bool
b = expand letLoop [Red, Green]

expand whereLoop score [Blue]

c :: Box -> Int
c = expand alternatives [Small, Large]
