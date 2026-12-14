-- Uses of macros of a module compiled to bytecode: no interface file
-- is written, the table comes from memory. The imports serve only
-- macros: marking them used is a later task.
module Use where

import Lib
import qualified Lib as L

a :: (Char, Int)
a = expand swap (1 :: Int, 'c')

b :: Bool
b = expand L.allOf [True, False]

t :: expand pairOf Int
t = (1, 2)

m :: Bool
m = expand check (a :@ Opt)

d :: Maybe Int
d = expand describe (Desc Just 1)

z :: Int
z = expand applyTo 2 double
