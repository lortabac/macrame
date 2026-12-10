{-# LANGUAGE GADTs #-}

module MalformedShapeGadt where

import Macrame (Expr, Macro)

data Desc where
  Desc :: Expr -> Desc

desc :: Macro (Desc -> Expr)
macro desc _x = 1
