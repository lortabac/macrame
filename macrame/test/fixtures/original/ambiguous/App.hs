-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- insert lands alone (x) and inside code (y): two errors.
module App (x, y) where

import Lib (add, addTo)

x = expand add 'a' mempty

y = expand addTo mempty
