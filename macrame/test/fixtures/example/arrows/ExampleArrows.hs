{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Types written in an expression, with the keyword type.
module ExampleArrows where

import Macrame

data SumDesc = Sum Con [Constr]

arrows :: Macro SumDesc
macro arrows = Sum Shape [PosCon Arrow [type (Int -> Int)]]

boxes :: Macro SumDesc
macro boxes = Sum Box [PosCon Full [type (Maybe Int)], PosCon Empty []]

sumType :: Macro (SumDesc -> Decls)
macro sumType (Sum T cons) = [d|
    data T = Spread cons
  |]

expand sumType (expand arrows)
expand sumType (expand boxes)

inc :: Shape
inc = Arrow (+ 1)

full :: Box
full = Full (Just 1)
