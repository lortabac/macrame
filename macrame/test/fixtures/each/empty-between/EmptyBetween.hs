{-# LANGUAGE TemplateHaskellQuotes #-}

-- A loop over an empty list between two fixed equations in a where
-- leaves them next to each other: they are joined, as at the top of a
-- declaration body.
module EmptyBetween where

import Macrame

data Color = Red | Green

score :: Macro (Var -> [Con] -> Decls)
macro score v cs = [d|
    v :: Color -> Int
    v c = g c
      where
        g Green = 1
        each g C | C <- cs = 2
        g _ = 0
  |]

expand score points []
