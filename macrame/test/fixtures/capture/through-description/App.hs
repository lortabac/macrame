-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Names of this module's clause land through another module's macro.
module App where

import Lib (Pair (..), addBoth)
import Macrame

a, b :: Int
a = 1
b = 2

pair :: Macro Pair
macro pair = Pair a b

g :: Int -> Int
g a = expand addBoth (expand pair)
