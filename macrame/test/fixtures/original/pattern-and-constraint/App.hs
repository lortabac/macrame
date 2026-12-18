-- Just and Show are hidden here.
module App (one, display, sizeOfIt) where

import Lib (fromJust', shown, size)
import Prelude hiding (Just, Show)

one :: Int
one = expand fromJust' (pure 1)

expand shown display

expand size sizeOfIt
