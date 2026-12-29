{-# LANGUAGE TemplateHaskellQuotes #-}

-- Lists of names, spread into a list at a sort variable. Another term
-- fixes the variable to Expr or to Ty, then the names fit.
module ListNamesVariables where

import Macrame

data Color = Red

one, two :: Int
one = 1
two = 2

double :: Macro (Expr -> Expr)
macro double x = x * 2

maybeOf :: Macro (Ty -> Ty)
macro maybeOf t = [t| Maybe t |]

names :: Macro [Var]
macro names = [one, two]

-- The list comes first: it fixes a.
mapList :: Macro ([a] -> Macro (a -> Expr) -> Expr)
macro mapList xs f = each [ expand f x | x <- xs ]

foldTy :: Macro ([a] -> Macro (a -> Ty) -> Ty)
macro foldTy [] _ = [t| Int |]
macro foldTy (x : xs) f = [t| expand f x -> expand foldTy xs f |]

-- The macro comes first: it fixes a.
mapAll :: Macro (Macro (a -> Expr) -> [a] -> Expr)
macro mapAll f xs = each [ expand f x | x <- xs ]

variable :: Macro ([Expr] -> [Var] -> Expr)
macro variable es vars = expand mapList [spread es, spread vars] double

single :: Macro (Expr -> Var -> Expr)
macro single e v = expand mapList [e, v] double

chain :: Macro ([Expr] -> Var -> [Var] -> Expr)
macro chain es v vars = expand mapList [spread es, spread (v : vars)] double

chainOfExprs :: Macro (Var -> [Expr] -> Expr)
macro chainOfExprs v es = expand mapList [spread (v : es)] double

used :: Macro ([Expr] -> Expr)
macro used es = expand mapList [spread es, spread (expand names)] double

written :: Macro ([Expr] -> [Var] -> Expr)
macro written es vars = expand mapList [spread es, spread [1, spread vars]] double

loop :: Macro ([Expr] -> [Var] -> Expr)
macro loop es vars =
  expand mapList [spread es, spread (each [ v | v <- vars ])] double

types :: Macro ([Ty] -> [Con] -> Ty)
macro types tys cons = expand foldTy [spread tys, spread cons] maybeOf

macroFirst :: Macro ([Var] -> [Expr] -> Expr)
macro macroFirst vars es = expand mapAll double [spread vars, spread es]

a1, a2, a3, a4, a5, a6, a7, a8 :: [Int]
a1 = expand variable [3 + 4] [one, two]
a2 = expand single 5 one
a3 = expand chain [3 + 4] one [two]
a4 = expand chainOfExprs one [3 + 4]
a5 = expand used [3 + 4]
a6 = expand written [3 + 4] [one, two]
a7 = expand loop [3 + 4] [one, two]
a8 = expand macroFirst [one, two] [3 + 4]

t :: expand types [[Bool], Char] [Color, Int]
t _ _ _ _ = 1
