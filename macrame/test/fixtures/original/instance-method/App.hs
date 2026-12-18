-- show is hidden here.
module App (T (..)) where

import Lib (showing)
import Prelude hiding (show)

data T = T

expand showing T "a T"
