{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration macro whose data declaration takes its name from an
-- argument.
module Lib (unitType) where

import Macrame

unitType :: Macro (Con -> Decls)
macro unitType N = [d|
    data N = N
  |]
