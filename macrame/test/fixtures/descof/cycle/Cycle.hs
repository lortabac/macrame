{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration that leads back to its own description. The use that
-- reads it is abandoned with no message.
module Cycle where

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

f :: Macro (DataDesc -> Ty)
macro f _ = [t| Int |]

data T = T (expand f (expand descOf T))

ts :: [(String, Int)]
ts = expand outline (expand descOf T)
