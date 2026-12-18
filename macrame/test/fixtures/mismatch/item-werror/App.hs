-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- first = id: Prelude's id, though the other use generates a field id.
module App where

import Desc (item)
import Gen

expand record (expand item)

expand firstField (expand item)
