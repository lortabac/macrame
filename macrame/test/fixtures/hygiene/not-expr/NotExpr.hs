-- A local binder is accepted only at Expr.
module NotExpr where

import Macrame

mkVar :: Macro (Var -> Expr)
macro mkVar v = v

mkTy :: Macro (Ty -> Expr)
macro mkTy t = (undefined :: t)

applyM :: Macro (Macro (Expr -> Expr) -> Expr)
macro applyM m = expand m 1

both :: Macro (a -> a -> Expr)
macro both _p _q = ()

mapE :: Macro (Macro (a -> Expr) -> [a] -> Expr)
macro mapE f xs = each [ expand f x | x <- xs ]

atVar :: Macro (Expr -> Expr)
macro atVar x = (\o -> expand mkVar o) x

atTy :: Macro (Expr -> Expr)
macro atTy x = (\o -> expand mkTy o) x

atMacro :: Macro (Expr -> Expr)
macro atMacro x = (\f -> expand applyM f) x

atSortVariable :: Macro (Var -> Expr)
macro atSortVariable v = (\o -> expand both v o) ()

atPolymorphicMacro :: Macro (Expr -> Expr)
macro atPolymorphicMacro x = (\f -> expand mapE f [1]) x

inLoop :: Macro ([Con] -> Expr)
macro inLoop cs = each [ \o -> (C, expand mkVar o) | C <- cs ]

loopFunction :: Macro ([Con] -> Expr)
macro loopFunction cs = let each f C | C <- cs = True in expand mkVar f
