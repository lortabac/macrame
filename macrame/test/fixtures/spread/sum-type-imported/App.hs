-- A sum type from a description of another module.
module App where

import Lib (shape, sumType)

expand sumType (expand shape)

area :: Shape -> Double
area s = case s of
  Circle r -> 3 * r * r
  Rect w h -> w * h
  Empty -> 0
