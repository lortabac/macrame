{-# LANGUAGE NamedFieldPuns #-}

-- Names with one spelling in one use, where only some are captured:
-- one error for each captured one.
module SameSpellingCaptured where

import Lib
import Macrame

newtype T = T {total :: Int}

x :: Int
x = 99

getX :: Macro Expr
macro getX = x

-- The second of two names.
second :: Macro (Var -> Expr)
macro second v = (x, \v -> x + 1)

-- One clause used twice, the first time captured.
twice :: Macro (Var -> Expr)
macro twice v = (\v -> expand getX + 1, expand getX)

-- The other way round. There is one error for both uses, with the chain
-- of the first one, which is not captured.
twiceLast :: Macro (Var -> Expr)
macro twiceLast v = (expand getX, \v -> expand getX + 1)

-- Both are captured.
both :: Macro Expr
macro both = x + x

-- A captured name, and a built one that the use is meant to take.
built :: Macro (Var -> Expr)
macro built v = \v -> b + x
  where b = "x"

-- A head variable as a pun: GHC gives the variable the place of the
-- field, not that of the name.
pun :: Macro (Var -> Expr)
macro pun f = T {f}

punned :: Macro Expr
macro punned = expand pun total

-- The second x goes through a macro of another module.
through :: Macro (Var -> Expr)
macro through v = (x, \v -> expand plusOne x)

f1 :: (Int, Int -> Int)
f1 = expand second x

f2 :: (Int -> Int, Int)
f2 = expand twice x

f3 :: Int -> Int
f3 x = expand both

f4 :: Int -> Int
f4 = expand built x

f5 :: Int -> T
f5 total = expand punned

f6 :: (Int, Int -> Int)
f6 = expand twiceLast x

f7 :: (Int, Int -> Int)
f7 = expand through x
