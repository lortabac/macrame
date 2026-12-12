-- An expression macro that returns a type, used in types.
module TypeOf where

import Macrame (Expr, Macro, Ty, (:::))

typeOf :: Macro ((Expr ::: Ty) -> Ty)
macro typeOf (_ :: t) = t

userAge :: Int
userAge = 30

x :: expand typeOf (userAge :: Int)
x = userAge

z :: Int
z = (userAge :: expand typeOf (userAge :: Int))
