-- Nested loops: a later generator over a variable of an earlier one, a
-- loop inside a copy, and sibling loops with the same variable.
module Nested where

import Macrame

data Group = Group Con [Con]

pairs :: Macro ([Group] -> Expr)
macro pairs groups =
  each [ label | Group G cs <- groups, C <- cs, let label = show (G ++ C) ]

inner :: Macro ([Group] -> Expr)
macro inner groups =
  each [ (label, each [ name | C <- cs, let name = show C ])
       | Group G cs <- groups
       , let label = show G ]

siblings :: Macro ([Expr] -> [Expr] -> Expr)
macro siblings xs ys = (each [ x | x <- xs ], each [ x | x <- ys ])

names :: [String]
names = expand pairs [Group Fruit [Apple, Pear], Group Veg [Leek]]

tree :: [(String, [String])]
tree = expand inner [Group Fruit [Apple, Pear], Group Veg []]

both :: ([Int], [Int])
both = expand siblings [1, 2] [3]
