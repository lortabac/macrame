-- Each argument is expanded once, before matching, even if the body
-- drops it. No dump: the module has errors.
module Discarded where

import Macrame (Expr, Macro)

data Shape = Circle Expr | Square Expr

area :: Macro (Shape -> Expr)
macro area (Circle _r) = 1

drop1 :: Macro (Expr -> Expr)
macro drop1 _x = 0

addTwice :: Macro (Expr -> Expr)
macro addTwice x = x + x

y :: Int
y = expand drop1 (expand area (Square 1))

z :: Int
z = expand addTwice (expand area (Square 1))
