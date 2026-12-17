-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Just and Show are hidden here.
module App (one, display, sizeOfIt) where

import Lib (Shape, fromJust', shown, size)
import Prelude hiding (Just, Show)

one :: Int
one = expand fromJust' (pure 1)

expand shown display

expand size sizeOfIt
