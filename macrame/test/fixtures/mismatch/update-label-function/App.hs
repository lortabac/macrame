-- A label of an update is never a generated function.
module App where

import Lib (R, bumped, defHelper)

expand defHelper

v :: R
v = expand bumped
