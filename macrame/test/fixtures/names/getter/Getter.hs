-- A macro whose result is a built name.
module Getter where

import Macrame

getter :: Macro (Var -> Var)
macro getter field = getField
  where getField = "get" ++ capitalize field

getSize :: Int -> Int
getSize = (+ 1)

config :: Int
config = 41

n :: Int
n = (expand getter size) config

-- A nested use as the argument of a macro that builds a name.
mkName :: Macro (Var -> Var)
macro mkName v = built
  where built = v ++ "Size"

m :: Int
m = (expand getter (expand mkName box)) 2

getBoxSize :: Int -> Int
getBoxSize = (* 2)
