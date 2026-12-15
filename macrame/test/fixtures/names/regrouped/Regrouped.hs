{-# LANGUAGE TemplateHaskellQuotes #-}

-- Equations built by a macro join the written ones.
module Regrouped where

import Macrame

caseOf :: Macro (Var -> Con -> Str -> Decls)
macro caseOf f C s = [d| fn C = s |]
  where fn = f

data Color = Red | Green | Blue

describe :: Color -> String
expand caseOf describe Red "red"
expand caseOf describe Green "green"
describe _ = "other"
