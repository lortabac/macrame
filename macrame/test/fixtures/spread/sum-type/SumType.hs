{-# LANGUAGE TemplateHaskellQuotes #-}

-- A sum type from a description: record constructors, a positional
-- one with no field.
module SumType where

import Macrame

data SumDesc = Sum Con [Constr]

shape :: Macro SumDesc
macro shape = Sum Shape
  [ RecCon Circle [radius :: Double]
  , RecCon Rect   [width :: Double, height :: Double]
  , PosCon Empty  [] ]

sumType :: Macro (SumDesc -> Decls)
macro sumType (Sum T cons) = [d|
    data T = Spread cons
  |]

expand sumType (expand shape)

area :: Shape -> Double
area s = case s of
  Circle r -> 3 * r * r
  Rect w h -> w * h
  Empty -> 0
