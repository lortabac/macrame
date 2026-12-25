{-# LANGUAGE TemplateHaskellQuotes #-}

-- Generated equations, joined with the written one after them.
module ExampleCases where

import Macrame

cases :: Macro (Var -> [Con] -> Decls)
macro cases f cs = [d|
    each f C
      | C <- cs
      , let label = show C
      = label
  |]

data Color = Red | Green | Blue

describe :: Color -> String
expand cases describe [Red, Green]   -- generates two equations of describe
describe _ = "other"                 -- joins them, as the last equation
