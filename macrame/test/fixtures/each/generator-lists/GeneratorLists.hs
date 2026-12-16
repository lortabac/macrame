-- Every kind of generator list.
module GeneratorLists where

import Macrame

data Meta = Note

three :: Macro [Expr]
macro three = [1, 2, 3]

headVariable :: Macro ([Expr] -> Expr)
macro headVariable xs = each [ x + 1 | x <- xs ]

loopVariable :: Macro ([[Expr]] -> Expr)
macro loopVariable xss = each [ x | xs <- xss, x <- xs ]

writtenOut :: Macro Expr
macro writtenOut = each [ x * 2 | x <- [1, 2, 3] ]

consVariable :: Macro ([Expr] -> Expr)
macro consVariable xs = each [ x | x <- 0 : xs ]

consLoop :: Macro ([Expr] -> Expr)
macro consLoop xs = each [ y | y <- 0 : each [ x + 1 | x <- xs ] ]

fromUse :: Macro Expr
macro fromUse = each [ x | x <- expand three ]

fromLoop :: Macro ([Expr] -> Expr)
macro fromLoop xs = each [ y | y <- each [ x * x | x <- xs ] ]

withMetadata :: Macro ([Expr] -> Expr)
macro withMetadata xs = each [ x | x <- xs :@ Note ]

a :: [Int]
a = expand headVariable [1, 2]

b :: [Int]
b = expand loopVariable [[1], [2, 3]]

c :: [Int]
c = expand writtenOut

d :: [Int]
d = expand consVariable [1]

e :: [Int]
e = expand consLoop [1, 2]

f :: [Int]
f = expand fromUse

g :: [Int]
g = expand fromLoop [2, 3]

h :: [Int]
h = expand withMetadata [4]
