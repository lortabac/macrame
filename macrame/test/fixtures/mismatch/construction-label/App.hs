-- A label of a construction is not judged.
module App where

import Lib (defHelper, one)

expand defHelper

v :: Int
v = expand one
