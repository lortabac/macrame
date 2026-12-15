{-# LANGUAGE TemplateHaskell #-}

-- A type a Template Haskell splice generates is not in the source: the
-- plain UnknownType.
module SpliceGeneratedType where

import Language.Haskell.TH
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

$(pure <$> dataD (pure []) (mkName "Gen") [] Nothing [normalC (mkName "Gen") []] [])

gens :: [(String, Int)]
gens = expand outline (expand descOf Gen)
