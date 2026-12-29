{-# LANGUAGE TemplateHaskellQuotes #-}

-- A spread in the brackets that end a ':' chain, in an expression and
-- in a type.
module ListTail where

import Macrame

one, two :: Int
one = 1
two = 2

list :: Macro ([Expr] -> Expr)
macro list xs = [spread xs]

function :: Macro ([Ty] -> Ty)
macro function [] = [t| Int |]
macro function (t : ts) = [t| t -> expand function ts |]

vars :: Macro (Expr -> [Var] -> Expr)
macro vars x vs = expand list (x : [spread vs])

several :: Macro (Expr -> [Var] -> Expr)
macro several x vs = expand list (x : 5 : [spread vs, 6])

nested :: Macro (Expr -> [Var] -> Expr)
macro nested x vs = expand list (x : (5 : [spread vs]))

tyVars :: Macro (Var -> [Var] -> Ty)
macro tyVars a vs = [t| Maybe (expand function (a : [spread vs])) |]

tyCons :: Macro (Con -> [Con] -> Ty)
macro tyCons c cs = [t| Maybe (expand function (c : [spread cs])) |]

tySeveral :: Macro (Var -> [Var] -> Ty)
macro tySeveral a vs =
  [t| Maybe (expand function (a : Char : [spread vs, Bool])) |]

tyNested :: Macro (Var -> [Var] -> Ty)
macro tyNested a vs = [t| Maybe (expand function (a : (Char : [spread vs]))) |]

a1, a2, a3 :: [Int]
a1 = expand vars 0 [one, two]
a2 = expand several 0 [one, two]
a3 = expand nested 0 [one, two]

t1 :: a -> b -> expand tyVars a [b]
t1 _ _ = Nothing

t2 :: expand tyCons Bool [Char]
t2 = Nothing

t3 :: a -> b -> expand tySeveral a [b]
t3 _ _ = Nothing

t4 :: a -> b -> expand tyNested a [b]
t4 _ _ = Nothing
