module NotJudged where

import Macrame

data Shape = Circle Expr | Square Expr

-- A head does not read: not judged.
area :: Macro (Shape -> Expr)
macro area (Circle _r) = 1
macro area [] = 1

-- Reads, and is judged.
perimeter :: Macro (Shape -> Expr)
macro perimeter (Square _s) = 1
