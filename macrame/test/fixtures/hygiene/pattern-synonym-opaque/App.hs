{-# LANGUAGE Arrows #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

-- The names left as written are imported here.
module App where

import Control.Arrow (returnA)
import Language.Haskell.TH.Syntax (lift)
import Lib

expand inSplice InSplice

expand inProc InProc

expand construction Construction

expand afterPattern AfterPattern
