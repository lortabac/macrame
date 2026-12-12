module NoMatch where

import Macrame (Expr, Macro)

data Shape = Circle Expr | Square Expr

area :: Macro (Shape -> Expr)
macro area (Circle _r) = 1

y :: Int
y = expand area (Square 2)

c :: Macro Expr
macro c = expand area (Square 1)

w :: Int
w = expand c
