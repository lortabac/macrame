{-# LANGUAGE TemplateHaskellQuotes #-}

-- The description and the declaration macro, used in another module.
module Lib (SumDesc (..), shape, sumType) where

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
