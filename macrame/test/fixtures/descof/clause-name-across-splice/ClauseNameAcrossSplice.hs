{-# LANGUAGE TemplateHaskell #-}

-- A name written in a clause before a splice reaches descOf through a
-- variable. It is resolved where the outermost use is, after the
-- splice, so it sees Late. Written as macro direct = expand descOf Late
-- here, it would be UnknownType: a name in the clause itself is looked
-- up where the macro's signature is.
module ClauseNameAcrossSplice where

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

colorsOf :: Macro Expr
macro colorsOf = expand wrap Late

$(pure [])

data Late = Late

lates :: [(String, Int)]
lates = expand colorsOf
