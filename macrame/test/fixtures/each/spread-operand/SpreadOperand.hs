-- A comprehension as the operand of a spread: in code and in a list
-- read against a list sort.
module SpreadOperand where

import Macrame

inCode :: Macro ([Expr] -> Expr)
macro inCode xs = [0, spread (each [ x * 2 | x <- xs ]), 9]

atSort :: Macro ([Expr] -> [Expr])
macro atSort xs = [0, spread (each [ x | x <- xs ])]

count :: Macro ([Expr] -> Expr)
macro count [] = 0 :: Int
macro count (_ : xs) = 1 + expand count xs

a :: [Int]
a = expand inCode [1, 2]

b :: Int
b = expand count (expand atSort [1, 2])
