module MalformedShapeImported where

import Macrame (Expr, Macro)
import Shape (Person)

person :: Macro (Person -> Expr)
macro person _x = 1
