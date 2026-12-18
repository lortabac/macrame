-- A helper written here never counts: only generated ones do.
module App where

import Lib (callHelper)

helper :: Int -> Int
helper = (* 2)

v :: Int
v = expand callHelper
