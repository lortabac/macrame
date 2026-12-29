{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type variable in a deriving list: the plugin writes it, and GHC
-- refuses it.
module VariablesInDeriving where

import Macrame

withShow :: Macro (Con -> [Var] -> Decls)
macro withShow T cs = [d|
    data T = T Int deriving (Show, spread cs)
  |]

expand withShow A [c]
