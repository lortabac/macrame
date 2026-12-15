-- A name binding that fails in a macro used by another macro.
module Lib (labelled, checked) where

import Macrame

labelled :: Macro (Var -> Expr)
macro labelled field = (label, field)
  where
    label = show (dropPrefix "user" field)

checked :: Macro (Var -> Expr)
macro checked f =
  expand labelled f
