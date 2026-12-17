-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list is written here, where Other's Red is in scope.
module Palette (colors) where

import Lib (enum)
import Macrame (Decls, Macro)
import Other (Hue (..))

colors :: Macro Decls
macro colors = [d|
    expand enum Color [Red, Green, Blue]
  |]
