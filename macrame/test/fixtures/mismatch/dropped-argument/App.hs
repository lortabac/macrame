-- helper is resolved in an argument that the clause drops.
module App where

import Lib (defHelper, first, helperCall)

expand defHelper

v :: Int
v = expand first 1 (expand helperCall)
