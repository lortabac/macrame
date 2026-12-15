{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration that leads back to its own description through a
-- variable. The use that reads it is abandoned with no message.
module CycleThroughVariable where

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

firstFieldType :: Macro (DataDesc -> Ty)
macro firstFieldType _ = [t| Int |]

w :: Macro (Con -> Ty)
macro w x = expand firstFieldType (expand descOf x)

data T = T (expand w T)

ts :: [(String, Int)]
ts = expand outline (expand descOf T)
