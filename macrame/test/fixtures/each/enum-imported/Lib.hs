{-# LANGUAGE TemplateHaskellQuotes #-}

-- An enumeration and a function that names each constructor, made by
-- loops, and used in another module.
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
