-- Imports a macro and only expands it.
module App (x) where

import Lib (swap)

x :: (Int, Int)
x = expand swap (1, 2)
