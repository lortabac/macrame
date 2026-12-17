-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Red, Green and Blue mean the constructors the use generates, not
-- Other's.
module App (Color (..), describe, red) where

import Palette (colors)

expand colors

red :: String
red = describe Red
