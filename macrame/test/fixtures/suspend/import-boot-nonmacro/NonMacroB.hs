module NonMacroB (x, pair) where

import {-# SOURCE #-} NonMacroA (P (..))

pair :: P
pair = undefined

x :: (Int, Int)
x = (1, 2)
