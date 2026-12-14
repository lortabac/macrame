{-# LANGUAGE TemplateHaskellQuotes #-}

-- The export list leaves out a generated name: it is not exported.
module Lib (Clicks (..), counter) where

import Macrame

counter :: Macro (Con -> Var -> Decls)
macro counter N inc = [d|
    newtype N = N Int
    inc :: N -> N
    inc (N n) = N (n + 1)
  |]

expand counter Clicks incClicks
