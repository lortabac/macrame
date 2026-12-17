-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module App (z) where

import Lib (dropped)

z :: Int
z = expand dropped 1
