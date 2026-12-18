-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A label of a construction is not judged.
module App where

import Lib (defHelper, one)

expand defHelper

v :: Int
v = expand one
