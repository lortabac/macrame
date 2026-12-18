-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A helper written here never counts: only generated ones do.
module App where

import Lib (callHelper)

helper :: Int -> Int
helper = (* 2)

v :: Int
v = expand callHelper
