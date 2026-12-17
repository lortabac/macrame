-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- The instance is for DescA's User.
module AppA () where

import DescA (userA)
import Gen

expand named (expand userA)
