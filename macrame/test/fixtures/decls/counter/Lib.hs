{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration macro with fixed names.
module Lib (counter) where

import Macrame

counter :: Macro (Con -> Var -> Decls)
macro counter N inc = [d|
    newtype N = N Int deriving Show
    inc :: N -> N
    inc (N n) = N (n + 1)
  |]
