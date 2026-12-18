-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- id here is Prelude's.
module Desc (item) where

import Gen
import Macrame (Macro)

item :: Macro RecordDesc
macro item = Record Item [id :: Int]
