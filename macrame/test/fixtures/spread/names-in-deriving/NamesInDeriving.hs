{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of class names in a deriving list.
module NamesInDeriving where

import Macrame

withShow :: Macro (Con -> [Con] -> Decls)
macro withShow T cs = [d|
    data T = T Int deriving (Show, spread cs)
  |]

only :: Macro (Con -> [Con] -> Decls)
macro only T cs = [d|
    data T = T Int deriving (spread cs)
  |]

expand withShow A [Eq, Ord]

expand only B []

expand only C [Eq]
