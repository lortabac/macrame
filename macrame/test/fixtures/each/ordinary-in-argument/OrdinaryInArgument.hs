-- In module code, each and Each are ordinary names, also in the
-- arguments a use copies into a body.
module OrdinaryInArgument where

import Macrame

data Box = Each Int

each :: [Int] -> [Int]
each = reverse

direct :: Macro (Expr -> Expr)
macro direct x = x

listOf :: Macro (Expr -> Expr)
macro listOf x = [x, x]

a :: [Int]
a = expand direct (each [1, 2])

b :: [[Int]]
b = expand listOf (each [x | x <- [3]])

c :: Box -> Int
c = expand direct (\(Each n) -> n)
