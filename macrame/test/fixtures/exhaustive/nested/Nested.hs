module Nested where

import Macrame

zipped :: Macro ([Expr] -> [Expr] -> Expr)
macro zipped [] [] = 1
macro zipped (_x : _xs) (_y : _ys) = 1

data Tree = Leaf Var | Node [Tree]

tree :: Macro (Tree -> Expr)
macro tree (Leaf _v) = 1
macro tree (Node []) = 1

pair :: Macro (([Expr], Expr) -> Expr)
macro pair ([], _x) = 1

short :: Macro ([Expr] -> Expr)
macro short [] = 1
macro short [_x] = 1

data Colour = Red | Orange | Yellow | Green | Blue | Violet

colour :: Macro (Colour -> Expr)
macro colour Red = 1

-- A shape in a list in a shape.
data Item = Plus Expr Expr | Neg Expr

data Box = Box [Item]

box :: Macro (Box -> Expr)
macro box (Box []) = 1
macro box (Box (Plus _a _b : _rest)) = 1
