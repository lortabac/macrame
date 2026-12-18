{-# LANGUAGE RecordWildCards #-}

-- helper is not in scope here: GHC reports it.
module App (t) where

import Lib (R (..), total)

t :: Int
t = expand total (R 1)
