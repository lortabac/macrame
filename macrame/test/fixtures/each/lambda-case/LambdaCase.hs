{-# LANGUAGE LambdaCase #-}

-- Alternative loops, in case and \case.
module LambdaCase where

import Macrame

data Shape = Dot | Box Int Int | Line Int Int

-- Each C with a let, then a fixed alternative.
names :: Macro ([Con] -> Expr)
macro names cons = \case
  Each C {} | C <- cons, let label = show C -> label
  _ -> "other"

-- Each Con a b: the constructor and its fields.
areas :: Macro ([Con] -> Expr)
macro areas cons = \s -> case s of
  Each C w h | C <- cons -> w * h
  Dot -> 0

-- Each (a : as): a pattern in parentheses.
rests :: Macro ([Con] -> Expr)
macro rests cons = \case
  Each (C {} : rest) | C <- cons -> rest
  _ -> []

-- A where part, copied with each alternative.
doubled :: Macro ([Con] -> Expr)
macro doubled cons = \case
  Each C {} | C <- cons -> twice
    where
      twice = 2 :: Int
  _ -> 0

shapeName :: Shape -> String
shapeName = expand names [Dot, Box]

area :: Shape -> Int
area = expand areas [Box, Line]

afterFirst :: [Shape] -> [Shape]
afterFirst = expand rests [Dot, Box]

two :: Shape -> Int
two = expand doubled [Dot, Line]
