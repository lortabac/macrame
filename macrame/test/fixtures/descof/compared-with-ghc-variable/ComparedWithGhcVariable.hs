-- A type name that arrives through a head variable is compared with
-- GHC.
-- The test plugin removes the declaration of Gen after the plugin ran,
-- so GHC does not find it. The dump still shows Gen: it is printed by
-- the plugin.
module ComparedWithGhcVariable where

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

data Gen = Gen

gens :: [(String, Int)]
gens = expand wrap Gen
