-- descOf is used only through expand.
module App (Fruit (..), fruits) where

import Macrame (Constr, DataDesc (..), Expr, Macro)
import Macrame (descOf)

data Fruit = Apple | Pear

count :: Macro ([Constr] -> Expr)
macro count [] = 0
macro count (_ : cs) = 1 + expand count cs

names :: Macro (DataDesc -> Expr)
macro names (DataDesc _ cs) = expand count cs

fruits :: Int
fruits = expand names (expand descOf Fruit)
