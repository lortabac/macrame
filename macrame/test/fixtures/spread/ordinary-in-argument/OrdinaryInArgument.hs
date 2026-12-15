-- In module code, spread and Spread are ordinary names, also in the
-- arguments a use copies into a body.
module OrdinaryInArgument where

import Macrame

data Box = Spread Int

spread :: Int -> Int
spread = (+ 1)

listOf :: Macro (Expr -> Expr)
macro listOf x = [x, 0]

direct :: Macro (Expr -> Expr)
macro direct x = x

a :: [Int]
a = expand listOf (spread 1)

b :: Int
b = expand direct (spread 1)

c :: Box
c = Spread (spread 2)

unbox :: Box -> Int
unbox (Spread n) = n
