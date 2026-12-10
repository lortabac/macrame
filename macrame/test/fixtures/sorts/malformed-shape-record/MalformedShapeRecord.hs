module MalformedShapeRecord where

import Macrame (Expr, Macro, Var)

data Person = Person {name :: Var, age :: Expr}

person :: Macro (Person -> Expr)
macro person _x = 1
