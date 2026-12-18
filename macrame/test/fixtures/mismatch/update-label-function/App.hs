-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A label of an update is never a generated function.
module App where

import Lib (R, bumped, defHelper)

expand defHelper

v :: R
v = expand bumped
