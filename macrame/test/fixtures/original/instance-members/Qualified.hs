{-# LANGUAGE TemplateHaskellQuotes #-}

-- The class is in scope only qualified: its members still resolve.
module Qualified (listyQ) where

import GHC.IsList qualified as L
import Macrame (Con, Decls, Macro)

listyQ :: Macro (Con -> Decls)
macro listyQ T = [d|
    instance L.IsList T where
      type Item T = Bool
      fromList _ = T
      toList _ = []
  |]
