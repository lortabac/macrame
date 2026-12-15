-- A string placeholder in an expression macro.
module Labelled where

import Macrame

labelled :: Macro (Var -> Expr)
macro labelled field = (label, field)
  where label = show (dropPrefix "user" field)

userName :: String
userName = "Ann"

d :: (String, String)
d = expand labelled userName
