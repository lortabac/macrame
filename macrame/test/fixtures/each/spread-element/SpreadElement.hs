-- The element of a comprehension loop can't be a spread.
module SpreadElement where

import Macrame

flat :: Macro ([[Expr]] -> Expr)
macro flat xss = each [ spread xs | xs <- xss ]

upper :: Macro ([[Expr]] -> Expr)
macro upper xss = each [ Spread xs | xs <- xss ]
