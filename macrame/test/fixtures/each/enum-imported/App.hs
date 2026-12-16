{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A loop loaded from another module. The import is used only by the
-- expansion, so GHC warns about it.
module App where

import Lib (enum)

expand enum Size [Small, Large]

small :: String
small = describe Small
