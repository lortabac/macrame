module App (a, d) where

import Lib (getTotal, mkC, mkD)

a :: Int
a = expand getTotal (expand mkC 1)

d = expand mkD
