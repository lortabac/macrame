-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Case 3: another User is in scope here.
module DescC (userC) where

import Gen
import Macrame (Macro)
import Other (User)

userC :: Macro RecordDesc
macro userC = Record User [nameC :: String]
