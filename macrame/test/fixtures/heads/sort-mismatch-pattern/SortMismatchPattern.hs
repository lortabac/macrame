-- Patterns the sort of their place does not allow.
module SortMismatchPattern where

import Macrame (Con, Expr, Macro, Str, Var)

data Desc = Record Con

m1 :: Macro (Var -> Expr)
macro m1 [a, b] = 1

m2 :: Macro (Str -> Expr)
macro m2 (a : as) = 1

m3 :: Macro (Str -> Expr)
macro m3 (a, b) = 1

m4 :: Macro ((Expr, Expr, Expr) -> Expr)
macro m4 (a, b) = 1

m5 :: Macro (Var -> Expr)
macro m5 () = 1

m6 :: Macro (Var -> Expr)
macro m6 (p :: t) = 1

m7 :: Macro (Desc -> Expr)
macro m7 (Just x) = 1

m8 :: Macro (Con -> Expr)
macro m8 (T a) = 1

m9 :: Macro (Var -> Expr)
macro m9 T = 1

m10 :: Macro (Con -> Expr)
macro m10 M.T = 1

m11 :: Macro (Var -> Expr)
macro m11 1 = 1

m12 :: Macro (Con -> Expr)
macro m12 "s" = 1

m13 :: Macro (Macro (Expr -> Expr) -> Expr)
macro m13 (C x) = 1

m14 :: Macro (a -> a)
macro m14 1 = 1

m15 :: Macro ([Expr] -> Expr)
macro m15 ((:) a b) = 1
