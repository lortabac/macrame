{-# LANGUAGE TemplateHaskellQuotes #-}

-- Lists of names and strings, spread into a list of expressions or of
-- types that another macro takes.
module ListNames where

import Macrame

data Color = Red | Green
  deriving (Show)

one, two :: Int
one = 1
two = 2

f :: Int -> Int -> Int -> Int
f x y z = x + y + z

shown :: Macro ([Expr] -> Expr)
macro shown [] = ""
macro shown (x : xs) = show x ++ expand shown xs

function :: Macro ([Ty] -> Ty)
macro function [] = [t| Int |]
macro function (t : ts) = [t| t -> expand function ts |]

-- At [Expr].
vars :: Macro ([Var] -> Expr)
macro vars vs = expand shown [spread vs]

cons :: Macro ([Con] -> Expr)
macro cons cs = expand shown [spread cs]

strs :: Macro ([Str] -> Expr)
macro strs ss = expand shown [spread ss]

mixed :: Macro (Expr -> [Var] -> [Str] -> Expr)
macro mixed x vs ss = expand shown [x, spread vs, 'c', spread ss]

consed :: Macro (Expr -> [Var] -> Expr)
macro consed x vs = expand shown (x : [spread vs])

-- At [Ty], written in an expression and in a type.
tyVars :: Macro ([Var] -> Ty)
macro tyVars vs = expand function [spread vs]

tyCons :: Macro ([Con] -> Ty)
macro tyCons cs = expand function [spread cs]

tyVarsInType :: Macro ([Var] -> Ty)
macro tyVarsInType vs = [t| Maybe (expand function [Bool, spread vs]) |]

tyConsInType :: Macro ([Con] -> Ty)
macro tyConsInType cs = [t| Maybe (expand function [spread cs]) |]

-- As a body.
listSort :: Macro ([Var] -> [Expr])
macro listSort vs = [spread vs]

viaBody :: Macro ([Var] -> Expr)
macro viaBody vs = expand shown (expand listSort vs)

-- In the list of a generator: y is an Expr.
generator :: Macro ([Var] -> Expr)
macro generator vs = each [ y + 1 | y <- [spread vs] ]

-- In a list written out, spread into code.
written :: Macro (Expr -> [Var] -> Expr)
macro written x vs = f (spread [x, spread vs])

a1, a2, a3, a4, a5, a6 :: String
a1 = expand vars [one, two]
a2 = expand cons [Red, Green]
a3 = expand strs ["a", "b"]
a4 = expand mixed (1 < one) [one, two] ["a"]
a5 = expand vars []
a6 = expand consed 'c' [one, two]

t1 :: a -> b -> expand tyVars [a, b]
t1 _ _ _ _ = 1

t2 :: expand tyCons [Bool, Color]
t2 _ _ = 2

t3 :: a -> expand tyVarsInType [a]
t3 _ = Nothing

t4 :: expand tyConsInType [Color]
t4 = Nothing

b1 :: String
b1 = expand viaBody [one, two]

b2 :: [Int]
b2 = expand generator [one, two]

b3 :: Int
b3 = expand written 3 [one, two]
