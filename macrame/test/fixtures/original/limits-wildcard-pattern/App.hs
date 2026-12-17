{-# LANGUAGE RecordWildCards #-}
-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- helper is not in scope here: GHC reports it.
module App (t) where

import Lib (R (..), total)

t :: Int
t = expand total (R 1)
