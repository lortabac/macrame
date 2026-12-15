{-# LANGUAGE TemplateHaskellQuotes #-}

-- An exported declaration macro whose body uses one that is not
-- exported.
module Lib (pairOf) where

import Macrame

helper :: Macro (Var -> Decls)
macro helper v = [d|
    v :: Int
    v = 0
  |]

pairOf :: Macro (Var -> Var -> Decls)
macro pairOf a b = [d|
    expand helper a
    expand helper b
  |]
