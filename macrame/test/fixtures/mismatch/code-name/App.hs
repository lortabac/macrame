-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A name in code refers to Lib's helper; another use generates one.
module App where

import Lib (codeHelper, defHelper)

expand defHelper

v :: Int
v = expand codeHelper
