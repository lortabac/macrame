{-# LANGUAGE TemplateHaskell #-}

-- Each imported macro is used only in a new place: no import is
-- unused. A name resolved in Lib works in a quotation and a splice.
module App where

import Language.Haskell.TH (ExpQ, charL, integerL, litE)
import Lib (double, pair, swap, upper)

parsed :: (Int, Int)
parsed = read @(expand pair Int) "(1,2)"

swapped :: ExpQ
swapped = [| expand swap (1, 2) |]

answer :: Integer
answer = $(litE (integerL (expand double 21)))

shout :: ExpQ
shout = [| expand upper 'a' |]

big :: Char
big = $(litE (charL (expand upper 'a')))
