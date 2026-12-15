{-# LANGUAGE TemplateHaskellQuotes #-}

-- Four example types, through consumers that show the parts
-- of the description: constructor names, field counts, field names and
-- field types.
module Shapes where

import Macrame

data Color = Red | Green | Blue

data Shape = Circle Double | Rect { width, height :: Double }

newtype Age = Age Int

data Void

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

-- The field names of the first record constructor.
labels :: Macro (DataDesc -> Expr)
macro labels (DataDesc _ cs) = expand recLabels cs

recLabels :: Macro ([Constr] -> Expr)
macro recLabels [] = []
macro recLabels (RecCon _ fs : _) = expand names fs
macro recLabels (PosCon _ _ : rest) = expand recLabels rest

names :: Macro ([Field] -> Expr)
macro names [] = []
macro names ((f :: _) : rest) = n : expand names rest
  where n = show f

-- The type of the first field of the first constructor.
firstFieldType :: Macro (DataDesc -> Ty)
macro firstFieldType (DataDesc _ (PosCon _ (t : _) : _)) = [t| t |]
macro firstFieldType (DataDesc _ (RecCon _ ((_ :: t) : _) : _)) = [t| t |]

colors :: [(String, Int)]
colors = expand outline (expand descOf Color)

shapes :: [(String, Int)]
shapes = expand outline (expand descOf Shape)

ages :: [(String, Int)]
ages = expand outline (expand descOf Age)

voids :: [(String, Int)]
voids = expand outline (expand descOf Void)

shapeLabels :: [String]
shapeLabels = expand labels (expand descOf Shape)

radius :: expand firstFieldType (expand descOf Shape)
radius = 1

years :: expand firstFieldType (expand descOf Age)
years = 1
