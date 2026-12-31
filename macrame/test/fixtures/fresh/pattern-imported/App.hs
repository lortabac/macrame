module App where

import Lib (Pos (..), fields, perConstructor)

data P = P Int Bool

data T = T0 | T1 Int | T2 Bool Char

useFields :: P -> Int
useFields = expand fields (Pos P [Int, Bool])

expand perConstructor count T [Pos T0 [], Pos T1 [Int], Pos T2 [Bool, Char]]
