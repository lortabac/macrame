{-# LANGUAGE TemplateHaskellQuotes #-}

module SuspendedName where

import Macrame (Expr, Macro)

data Desc = Desc Feild

type S = Exprt

m :: Macro Exprr
macro m x
  | x = [| x |]

n :: Macro Desc
macro n = 1

o :: Macro S
macro o = 1

a, b :: Macro Bad
macro a = 1
macro b = 2
