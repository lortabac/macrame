-- A macro that takes another macro and applies it, and one that passes
-- descOf to it.
module Lib where

import Macrame

-- Each constructor's name and how many fields it has.
outline :: Macro (DataDesc -> Expr)
macro outline (DataDesc _ cs) = expand constrs cs

constrs :: Macro ([Constr] -> Expr)
macro constrs [] = []
macro constrs (PosCon c tys : rest) = (n, expand count tys) : expand constrs rest
  where n = show c
macro constrs (RecCon c fs : rest) = (n, expand countFields fs) : expand constrs rest
  where n = show c

count :: Macro ([Ty] -> Expr)
macro count [] = 0
macro count (_ : ts) = 1 + expand count ts

countFields :: Macro ([Field] -> Expr)
macro countFields [] = 0
macro countFields (_ : fs) = 1 + expand countFields fs

applyTo :: Macro (Macro (Con -> DataDesc) -> Con -> Expr)
macro applyTo f x = expand outline (expand f x)

-- descOf is only passed by name, in this clause.
m :: Macro (Con -> Expr)
macro m x = expand applyTo descOf x
