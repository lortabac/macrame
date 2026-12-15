-- A description named by a macro and used twice.
module ReusedClause where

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

user :: Macro DataDesc
macro user = expand descOf User

data User = User { userName :: String, userAge :: Int }

userOutline :: [(String, Int)]
userOutline = expand outline (expand user)

userLabels :: [String]
userLabels = expand labels (expand user)
