-- A signature with an ambiguous name: the macro is suspended, its uses
-- get stand-ins, and GHC reports the ambiguity.
module Amb where

import Lib
import Macrame

data Thing = MkThing

m :: Macro (Thing -> Expr)
macro m _ = 1

x :: Int
x = expand m MkThing

y :: expand m Int -> Int
y _ = 1
