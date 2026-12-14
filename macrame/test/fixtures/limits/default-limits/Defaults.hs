-- The uses of max-expansions, max-depth and max-nodes, under the
-- default limits.
module Defaults where

import Macrame (Expr, Macro)

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

addTwice :: Macro (Expr -> Expr)
macro addTwice x = x + x

p :: Bool
p = True

q :: Int
q = 1

many :: Bool
many = expand allOf [p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p, p]

deep :: Bool
deep = expand allOf [p, p, p, p, p, p, p, p, p, p, p, p]

big :: Int
big = expand addTwice (q + q + q)
