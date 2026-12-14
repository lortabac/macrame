-- The argument is under the limit set in opts, the result over it.
module MaxNodes where

import Macrame (Expr, Macro)

addTwice :: Macro (Expr -> Expr)
macro addTwice x = x + x

same :: Macro (Expr -> Expr)
macro same x = x

p :: Int
p = 1

y :: Int
y = expand addTwice (p + p + p)

-- Fine: the same argument, as the result.
z :: Int
z = expand same (p + p + p)
