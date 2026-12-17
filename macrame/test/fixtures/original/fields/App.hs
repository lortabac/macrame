-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module App (a, b, c, d, e, size, label) where

import Lib (both, getLabel, mkP, relabel, sizeOf)

-- App's own size and label.
size :: Bool
size = True

label :: Bool
label = False

a = expand mkP 1

b = expand both 2

c :: String
c = expand getLabel (expand mkP 3)

d = expand relabel (expand mkP 4)

e :: Int
e = expand sizeOf (expand mkP 5)
