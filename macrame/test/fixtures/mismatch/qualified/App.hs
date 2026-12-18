-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Lib.helper is written qualified: never judged.
module App where

import Lib (defHelper, qualHelper)

expand defHelper

v :: Int
v = expand qualHelper
