{-# LANGUAGE TemplateHaskellQuotes #-}

-- A field use that fails to expand is reported once, at the field. The
-- uses that read the declaration are abandoned with no message.
module FieldUseFails where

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

data Shape = Circle Ty | Square Ty

area :: Macro (Shape -> Ty)
macro area (Circle r) = [t| r |]

data T = T (expand area (Square Int))

ts :: [(String, Int)]
ts = expand outline (expand descOf T)

ts2 :: [(String, Int)]
ts2 = expand outline (expand descOf T)
