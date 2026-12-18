{-# LANGUAGE RecordWildCards, NoFieldSelectors #-}

-- A record wildcard binds the name.
module Wildcard where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

data R = R {sum :: Int}

f :: R -> Int
f R{..} = expand sumOf [1, 2]
