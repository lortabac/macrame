-- Uses a declaration macro of Lib.
module App where

import Lib (pairOf)

expand pairOf one two

three :: Int
three = one + two + 1
