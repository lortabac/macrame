{-# LANGUAGE TemplateHaskellQuotes #-}

-- The operand of a spread: a variable, a list written out, a ':'
-- chain, a use.
module Operands where

import Macrame

rev :: Macro ([Expr] -> [Expr])
macro rev [] = []
macro rev (x : xs) = [spread (expand rev xs), x]

variable :: Macro ([Expr] -> Expr)
macro variable xs = [spread xs]

written :: Macro (Expr -> Expr)
macro written x = [spread [x, x]]

chain :: Macro (Expr -> [Expr] -> Expr)
macro chain x xs = [spread (x : xs)]

used :: Macro ([Expr] -> Expr)
macro used xs = [spread (expand rev xs)]

revTy :: Macro ([Ty] -> [Ty])
macro revTy [] = []
macro revTy (t : ts) = [spread (expand revTy ts), t]

tyVariable :: Macro ([Ty] -> Ty)
macro tyVariable tys = [t| Either (spread tys) |]

tyWritten :: Macro (Ty -> Ty)
macro tyWritten t = [t| Either (spread [t, t]) |]

tyChain :: Macro (Ty -> [Ty] -> Ty)
macro tyChain t ts = [t| Either (spread (t : ts)) |]

tyUsed :: Macro ([Ty] -> Ty)
macro tyUsed ts = [t| Either (spread (expand revTy ts)) |]

a :: [Int]
a = expand variable [1, 2]

b :: [Int]
b = expand written 3

c :: [Int]
c = expand chain 1 [2, 3]

d :: [Int]
d = expand used [1, 2, 3]

v :: expand tyVariable [Int, Bool]
v = Left 1

e :: expand tyWritten Int
e = Left 1

f :: expand tyChain Int [Bool]
f = Right True

g :: expand tyUsed [Int, Bool]
g = Left True
