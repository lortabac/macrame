-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module App (x) where

import Lib (later)

x :: Int
x = expand later
