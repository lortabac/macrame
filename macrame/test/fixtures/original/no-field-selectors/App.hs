-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module App (a, d) where

import Lib (getTotal, mkC, mkD)

a :: Int
a = expand getTotal (expand mkC 1)

d = expand mkD
