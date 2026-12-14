-- The import serves only macros: marking it used is a later task.
module Use (v, w) where

import Lib (outer, pub)

v :: Int
v = expand pub 40

w :: Bool
w = expand outer
