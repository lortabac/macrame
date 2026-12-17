-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- The instance is for Other's User, not the generated one.
module AppC (User (..), c) where

import DescC (userC)
import Gen
import Other qualified

expand record (expand userC)

expand named (expand userC)

c :: String
c = name (Other.User "c")
