-- A name in code refers to Lib's helper; another use generates one.
module App where

import Lib (codeHelper, defHelper)

expand defHelper

v :: Int
v = expand codeHelper
