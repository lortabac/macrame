-- The right side of '::' in a pattern that is not a variable.
module SortMismatchAnnotation where

import Macrame (Con, Expr, Macro, Ty, Var, (:::))

m1 :: Macro (Var ::: Ty -> Expr)
macro m1 (p :: Maybe t) = 1

m2 :: Macro (Var ::: Con -> Expr)
macro m2 (p :: T) = 1

m3 :: Macro (Var ::: Ty -> Expr)
macro m3 (p :: t :@ A) = 1

m4 :: Macro (Var ::: Ty -> Expr)
macro m4 (p :: forall a. a) = 1
