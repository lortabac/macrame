module App where

import Lib
import Macrame

data P = P Int Bool

equalP :: P -> P -> Bool
expand equalEqs equalP [PosCon P [Int, Bool]]

data S = N | B Int

equalS :: S -> S -> Bool
expand equalEqs equalS [PosCon N [], PosCon B [Int]]
equalS _ _ = False
