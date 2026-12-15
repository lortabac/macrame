{-# LANGUAGE TemplateHaskellQuotes #-}

-- Constructors from a list given at the use.
module Lib (sumType) where

import Macrame

sumType :: Macro (Con -> [Constr] -> Decls)
macro sumType T cons = [d|
    data T = Spread cons
  |]
