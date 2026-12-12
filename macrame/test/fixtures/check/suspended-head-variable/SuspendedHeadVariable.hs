-- A head variable spelled like a suspended macro is not that macro:
-- p and q are not suspended, so their errors are reported.
module SuspendedHeadVariable where
import Macrame (Expr, Macro)
a :: Macro (Expr -> Exprr)
macro a x = x
applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x k = expand k x
p :: Macro (Macro (Expr -> Expr) -> (Expr, Expr))
macro p a = (expand a 1, expand nope)
q :: Macro (Macro (Expr -> Expr) -> (Expr, Expr))
macro q a = (expand applyTo 1 a, expand nope2)
