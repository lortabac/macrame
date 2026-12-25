-- A repeated variable is a test. The clause alone does not cover two
-- different arguments.
module ExampleSame where

import Macrame

same :: Macro (Expr -> Expr -> Expr)
macro same x x = True

yes :: Bool
yes = expand same 1 1

no :: Bool
no = expand same 1 2
