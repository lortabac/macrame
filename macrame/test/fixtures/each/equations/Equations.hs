{-# LANGUAGE TemplateHaskellQuotes #-}

-- Equation loops, in every place an equation goes.
module Equations where

import Macrame

data Color = Red | Green | Blue

class Named a where
  nameOf :: a -> String

-- At the top of a declaration body, with a fallback after the loop.
warmth :: Macro ([Con] -> Decls)
macro warmth cons = [d|
    warm :: Color -> Bool
    each warm C | C <- cons = True
    warm _ = False
  |]

-- Two loops in a row: the parser joins them into one binding of each.
split :: Macro ([Con] -> [Con] -> Decls)
macro split yes no = [d|
    bright :: Color -> Bool
    each bright C | C <- yes = True
    each bright C | C <- no = False
  |]

-- In an instance body.
named :: Macro (Con -> [Con] -> Decls)
macro named T cons = [d|
    instance Named T where
      each nameOf C | C <- cons, let n = show C = n
  |]

-- In a let, in an expression body.
inLet :: Macro ([Con] -> Expr)
macro inLet cons =
  let each f C | C <- cons = True
      f _ = False
   in f

-- In a where, inside a declaration body, with fixed equations around.
inWhere :: Macro ([Con] -> Decls)
macro inWhere cons = [d|
    score :: Color -> Int
    score c = points c + 1
      where
        points :: Color -> Int
        points Green = 5
        each points C | C <- cons = 10
        points _ = 0
  |]

-- No patterns: one value per element, named by a placeholder of the
-- loop, with its signature from a signature loop.
constants :: Macro ([Var] -> Decls)
macro constants vs = [d|
    each [ name :: Int | v <- vs, let name = v ++ "Value" ]
    each name | v <- vs, let name = v ++ "Value" = 0
  |]

-- The function's name is a placeholder of the loop.
predicates :: Macro ([Con] -> Decls)
macro predicates cons = [d|
    each [ isC :: Color -> Bool | C <- cons, let isC = "is" ++ C ]
    each isC x | C <- cons, let isC = "is" ++ C = case x of { C -> True; _ -> False }
  |]

expand warmth [Red]

expand split [Red, Green] [Blue]

expand named Color [Red, Green, Blue]

expand inWhere [Red]

expand constants [one, two]

expand predicates [Red, Blue]

hot :: Color -> Bool
hot = expand inLet [Red]
