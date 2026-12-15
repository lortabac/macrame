-- Neither this module nor Lib names descOf: Lib2's clause does.
module App where

import Lib

data Color = Red | Green

colors :: [(String, Int)]
colors = expand outer Color
