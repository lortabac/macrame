module TypeError where

import Macrame

data Shape = Circle Expr | Square Expr

area :: Macro (Shape -> Expr)
macro area (Circle _r) = 1

bad :: Int
bad = "s"
