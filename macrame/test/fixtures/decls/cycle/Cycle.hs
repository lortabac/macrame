{-# LANGUAGE TemplateHaskellQuotes #-}

-- A line that uses its own macro again with the same arguments.
module Cycle where

import Macrame

loop :: Macro (Var -> Decls)
macro loop x = [d|
    expand loop x
  |]

expand loop a
