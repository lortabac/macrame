-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- In another module the name means Prelude's sum: no capture.
module App where

import Lib (sumOf)

f :: Int -> Int
f sum = sum + expand sumOf [1, 2]
