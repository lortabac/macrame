-- Each expansion has fresh names of its own, so two expansions of one
-- body are never the same term.
module Alpha where

import Macrame

lam :: Macro Expr
macro lam = \y -> y

same :: Macro (Expr -> Expr -> Expr)
macro same x x = x

-- Two expansions of lam differ: no clause matches.
a :: Int -> Int
a = expand same (expand lam) (expand lam)

spin :: Macro (Expr -> Expr)
macro spin _x = expand spin (\y -> y)

-- Each use repeats with another argument: the depth limit stops it.
b :: Int -> Int
b = expand spin 1
