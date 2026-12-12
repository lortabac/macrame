-- Uses where nothing fixes a sort variable.
module AmbiguousSort where

import Macrame

same :: Macro (a -> a)
macro same x = x

pair :: Macro (a -> a -> (a, a))
macro pair x y = (x, y)

both :: Macro (a -> b -> (a, b))
macro both x y = (x, y)

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo x k = expand k x

x1 = expand pair x y

x2 = expand same 1

x3 = expand both x y

x4 = expand applyTo x foo

inClause :: Macro Expr
macro inClause = expand same 1
