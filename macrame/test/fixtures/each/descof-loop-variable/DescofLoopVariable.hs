-- A type name that arrives through a loop variable. It is resolved in
-- this module, during expansion, like one that arrives through a head
-- variable.
module DescofLoopVariable where

import Macrame

outline :: Macro (DataDesc -> Expr)
macro outline (DataDesc _ cs) = expand constrs cs

constrs :: Macro ([Constr] -> Expr)
macro constrs [] = []
macro constrs (PosCon c _ : rest) = n : expand constrs rest
  where n = show c
macro constrs (RecCon c _ : rest) = n : expand constrs rest
  where n = show c

outlines :: Macro ([Con] -> Expr)
macro outlines ts = each [ expand outline (expand descOf T) | T <- ts ]

data Color = Red | Green

data Size = Small

names :: [[String]]
names = expand outlines [Color, Size]
