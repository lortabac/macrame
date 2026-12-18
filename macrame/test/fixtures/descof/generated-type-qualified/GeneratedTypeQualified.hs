{-# LANGUAGE TemplateHaskellQuotes #-}

-- A name written with another module's name is never one a use here
-- generates.
module GeneratedTypeQualified where

import Macrame
import Other qualified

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

gen :: Macro Decls
macro gen = [d| data Gen = Gen |]

expand gen

gens :: [(String, Int)]
gens = expand outline (expand descOf Other.Gen)
