module SharedBadShape where

import Macrame (Expr, Macro)

data Person = Person {name :: Expr}

first :: Macro (Person -> Expr)
macro first _x = 1

second :: Macro (Expr -> Person -> Expr)
macro second _x _y = 1
