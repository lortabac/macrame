module MalformedShapeContext where

import Macrame (Expr, Macro)
import Shape (Desc)

desc :: Macro (Desc -> Expr)
macro desc _x = 1
