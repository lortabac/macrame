-- The import of Inc is used only to pass inc by name.
module App (x) where

import Inc (inc)
import Lib (apply)

x :: Int
x = expand apply inc 1
