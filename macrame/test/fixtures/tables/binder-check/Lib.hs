module Lib (letIn) where

import Macrame (Expr, Macro, Var)

letIn :: Macro (Var -> Expr)
macro letIn v = let v = 1 in v
