-- A type name that arrives through a head variable. Such names are not
-- resolved yet: the use is left as written, and GHC reports the expand
-- it cannot find.
module VariableLeftAsWritten where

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

wrap :: Macro (Con -> Expr)
macro wrap T = expand outline (expand descOf T)

data Color = Red | Green

colors :: [(String, Int)]
colors = expand wrap Color
