{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A clause with constructors written out, loaded from its module. The
-- import is used only by the expansion, so GHC warns about it.
module App where

import Lib (made)

expand made T
