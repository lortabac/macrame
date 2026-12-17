-- A string literal in a body.
module Lib (greeting) where

import Macrame (Expr, Macro)

greeting :: Macro Expr
macro greeting = "hello"
