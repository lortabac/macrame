{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration macro that calls itself on the rest of a list.
module UnitTypes where

import Macrame

unitTypes :: Macro ([Con] -> Decls)
macro unitTypes [] = [d| |]
macro unitTypes (N : ns) = [d|
    data N = N deriving (Show, Eq)
    expand unitTypes ns
  |]

expand unitTypes [Red, Green, Blue]

colors :: [String]
colors = [show Red, show Green, show Blue]
