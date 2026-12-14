-- Macros of a module with code (Gen) and of one without (Lib). The
-- imports serve only macros: marking them used is a later task.
module Plain (c, d) where

import Gen (genPub)
import Lib (pub)

c :: Int
c = expand pub 4

d :: Int
d = expand genPub 5
