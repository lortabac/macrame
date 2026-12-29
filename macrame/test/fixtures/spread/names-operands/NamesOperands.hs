{-# LANGUAGE TemplateHaskellQuotes #-}

-- The operand of a spread of names: a variable, a list written out, a
-- ':' chain, a use, a use of a macro with a sort variable.
module NamesOperands where

import Macrame

one, two, three :: Int
one = 1
two = 2
three = 3

f :: Int -> Int -> Int -> Int
f a b c = a + b + c

rev :: Macro ([Var] -> [Var])
macro rev [] = []
macro rev (x : xs) = [spread (expand rev xs), x]

same :: Macro (a -> a)
macro same x = x

variable :: Macro ([Var] -> Expr)
macro variable vars = f (spread vars)

written :: Macro (Var -> Expr)
macro written v = f (spread [v, 5, v])

chain :: Macro (Var -> [Var] -> Expr)
macro chain v vars = f (spread (v : vars))

used :: Macro ([Var] -> Expr)
macro used vars = f (spread (expand rev vars))

poly :: Macro ([Var] -> Expr)
macro poly vars = f (spread (expand same vars))

tyVariable :: Macro ([Var] -> Ty)
macro tyVariable vars = [t| Either (spread vars) |]

tyWritten :: Macro (Var -> Ty)
macro tyWritten v = [t| Either (spread [v, Maybe v]) |]

tyChain :: Macro (Var -> [Var] -> Ty)
macro tyChain v vars = [t| Either (spread (v : vars)) |]

tyUsed :: Macro ([Var] -> Ty)
macro tyUsed vars = [t| Either (spread (expand rev vars)) |]

tyPoly :: Macro ([Var] -> Ty)
macro tyPoly vars = [t| Either (spread (expand same vars)) |]

e1 :: Int
e1 = expand variable [one, two, three]

e2 :: Int
e2 = expand written one

e3 :: Int
e3 = expand chain one [two, three]

e4 :: Int
e4 = expand used [one, two, three]

e5 :: Int
e5 = expand poly [one, two, three]

t1 :: a -> expand tyVariable [a, b]
t1 = Left

t2 :: a -> expand tyWritten a
t2 = Left

t3 :: a -> expand tyChain a [b]
t3 = Left

t4 :: a -> expand tyUsed [b, a]
t4 = Left

t5 :: a -> expand tyPoly [a, b]
t5 = Left
