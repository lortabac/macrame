-- This fixture only shows that the plugin says nothing here: the
-- messages are all GHC's.
module ImportsAllowed where

import Data.List hiding (expand)
import qualified Data.List as L (expand)

x :: Int
x = L.expand
