-- Generated code is at the use that produced it; arguments keep their
-- own locations.
module Locations where

import Macrame (Expr, Macro)

bad :: Macro Expr
macro bad = 'c' + 1

double :: Macro (Expr -> Expr)
macro double x = x * 2

plus1 :: Macro (Expr -> Expr)
macro plus1 x = x + 1

-- The body's code: at the use.
z :: Int
z = expand bad

-- The argument's code: where it was written.
y :: Int
y = expand double (expand plus1 (not 'c'))

-- A use in an argument: at that use.
v :: Int
v = expand double (expand bad)
