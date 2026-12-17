{-# LANGUAGE TemplateHaskellQuotes #-}

-- enum: describe refers to the constructors through the loop variable.
module Lib (enum) where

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
