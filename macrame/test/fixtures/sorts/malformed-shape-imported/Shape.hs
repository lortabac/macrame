module Shape where

import Macrame (Expr, Var)

data Person = Person {name :: Var, age :: Expr}
