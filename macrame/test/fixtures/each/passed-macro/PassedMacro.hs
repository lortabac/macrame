-- A loop variable of a macro sort, used after expand.
module PassedMacro where

import Macrame

double :: Macro (Expr -> Expr)
macro double x = x * 2

next :: Macro (Expr -> Expr)
macro next x = x + 1

applyAll :: Macro ([Macro (Expr -> Expr)] -> Expr -> Expr)
macro applyAll ms x = each [ expand m x | m <- ms ]

results :: [Int]
results = expand applyAll [double, next] 5
