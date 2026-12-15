-- A qualified name at a binder of a declaration macro of another
-- module.
module App where

import Lib (def)
import qualified Prelude as M

expand def M.limit Int 1
