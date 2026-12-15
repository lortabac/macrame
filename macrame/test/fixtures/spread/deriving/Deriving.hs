{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads in a deriving list.
module Deriving where

import Macrame

withShow :: Macro (Con -> [Ty] -> Decls)
macro withShow T cs = [d|
    data T = T Int deriving (Show, spread cs)
  |]

only :: Macro (Con -> [Ty] -> Decls)
macro only T cs = [d|
    data T = T Int deriving (spread cs)
  |]

expand withShow A [Eq, Ord]

expand only B []

expand only C [Eq]
