{-# LANGUAGE TemplateHaskellQuotes #-}

-- An enumeration and a function that names each constructor: a
-- comprehension loop makes the constructors, an equation loop the
-- function.
module Enum where

import Macrame

enum :: Macro (Con -> [Con] -> Decls)
macro enum T cons = [d|
    data T = Spread (expand nullary cons)
      deriving (Show, Eq, Enum, Bounded)

    describe :: T -> String
    each describe C
      | C <- cons
      , let label = show C
      = label
  |]

nullary :: Macro ([Con] -> [Constr])
macro nullary cons = each [ PosCon C [] | C <- cons ]

expand enum Color [Red, Green, Blue]

green :: String
green = describe Green
