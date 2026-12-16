-- A local binder passed to another macro is an Expr, under its fresh
-- name. The macro after expand is never a local binder.
module PassedAsExpr where

import Macrame

helper :: Macro (Expr -> Expr)
macro helper e = e + 1

inner :: Macro (Expr -> Expr)
macro inner e = let o = 1 in o + e

swap :: Macro (Expr -> Expr)
macro swap e = (e, e)

outer :: Macro (Expr -> Expr)
macro outer x = (\o -> expand helper o) x

capture :: Macro (Expr -> Expr)
macro capture x = (\o -> expand inner o) x

named :: Macro (Expr -> Expr)
macro named x = (\swap -> expand swap swap) x

wrap :: Macro (Expr -> Expr)
macro wrap e = \o -> e + o

-- wrap binds o too: the two get different numbers.
sameSpelling :: Macro (Expr -> Expr)
macro sameSpelling x = (\o -> expand wrap o) x

a :: Int -> Int
a o = expand outer o

b :: Int -> Int
b o = expand capture o

c :: (Int, Int)
c = expand named 1

d :: Int -> Int -> Int
d o = expand sameSpelling o
