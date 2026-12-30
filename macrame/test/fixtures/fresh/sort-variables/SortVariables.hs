-- A sort variable never stands for a fresh list or a fresh name.
module SortVariables where

import Macrame

listy :: Macro ([a] -> Expr)
macro listy _xs = 1

idm :: Macro (a -> Expr)
macro idm _x = 1

two :: Macro (a -> a -> Expr)
macro two _x _y = 1

nested :: Macro ([[a]] -> Expr)
macro nested _xss = 1

-- Alone, or in a list.
m1 :: Macro ([Ty] -> Expr)
macro m1 tys = expand idm xs
  where xs = freshLocals tys

m2 :: Macro ([Ty] -> Expr)
macro m2 tys = expand listy xs
  where xs = freshLocals tys

m3 :: Macro ([Ty] -> Expr)
macro m3 tys = expand listy (1 : xs)
  where xs = freshLocals tys

m4 :: Macro ([Ty] -> Expr)
macro m4 tys = expand nested [xs]
  where xs = freshLocals tys

-- With another argument.
m5 :: Macro ([Ty] -> Expr)
macro m5 tys = expand two 1 xs
  where xs = freshLocals tys

m6 :: Macro ([Ty] -> Var -> Expr)
macro m6 tys v = expand two v xs
  where xs = freshLocals tys

m7 :: Macro ([Ty] -> Expr -> Expr)
macro m7 tys e = expand two e xs
  where xs = freshLocals tys

m8 :: Macro ([Ty] -> Expr -> Expr)
macro m8 tys e = expand two xs e
  where xs = freshLocals tys

-- In a spread.
m9 :: Macro ([Ty] -> Expr)
macro m9 tys = expand listy [spread xs]
  where xs = freshLocals tys

m10 :: Macro ([Ty] -> Expr)
macro m10 tys = expand listy [spread (1 : xs)]
  where xs = freshLocals tys

m11 :: Macro ([Ty] -> [Expr] -> Expr)
macro m11 tys es = expand listy [spread es, spread xs]
  where xs = freshLocals tys

m12 :: Macro ([Ty] -> [Expr] -> Expr)
macro m12 tys es = expand listy [spread xs, spread es]
  where xs = freshLocals tys

m13 :: Macro ([Ty] -> [Var] -> Expr)
macro m13 tys vars = expand listy [spread vars, spread xs]
  where xs = freshLocals tys
