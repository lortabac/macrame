-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Case 2: no User in scope here.
module DescB (userB) where

import Gen
import Macrame (Macro)

userB :: Macro RecordDesc
macro userB = Record User [nameB :: String]
