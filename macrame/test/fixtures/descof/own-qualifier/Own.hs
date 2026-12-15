{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type named with the module's own qualifier. The type name in the
-- result is the argument as written.
module Own where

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

typeName :: Macro (DataDesc -> Ty)
macro typeName (DataDesc t _) = [t| t |]

data Color = Red | Green

colors :: [(String, Int)]
colors = expand outline (expand descOf Own.Color)

red :: expand typeName (expand descOf Own.Color)
red = Red
