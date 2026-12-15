{-# LANGUAGE TemplateHaskellQuotes #-}

-- A constructor declared infix with an identifier is a PosCon.
module BacktickConstructor where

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

-- The type of the first field of the first constructor.
firstFieldType :: Macro (DataDesc -> Ty)
macro firstFieldType (DataDesc _ (PosCon _ (t : _) : _)) = [t| t |]
macro firstFieldType (DataDesc _ (RecCon _ ((_ :: t) : _) : _)) = [t| t |]

data P = Int `Pair` Int

ps :: [(String, Int)]
ps = expand outline (expand descOf P)

left :: expand firstFieldType (expand descOf P)
left = 0
