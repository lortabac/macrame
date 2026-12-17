-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- User is resolved here: the generated one.
module AppB (User (..), b) where

import DescB (userB)
import Gen

expand record (expand userB)

expand named (expand userB)

b :: String
b = name (User "b")
