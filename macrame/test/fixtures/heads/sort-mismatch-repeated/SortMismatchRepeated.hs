-- A repeated variable with two different sorts.
module SortMismatchRepeated where

import Macrame (Con, Expr, Macro, Str, Ty, Var, (:::))

data Meta = Key Str

same :: Macro (Expr -> [Expr] -> Expr)
macro same x x = 1

pair :: Macro ((Expr, Ty) -> Expr)
macro pair (x, x) = 1

keyed :: Macro (Expr -> Expr)
macro keyed (x :@ Key x) = 1

types :: Macro (Var ::: Ty -> Var ::: Con -> Expr)
macro types (a :: t) (b :: t) = 1
