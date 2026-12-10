{-# LANGUAGE ExistentialQuantification #-}

module MalformedShapeExistential where

import Macrame (Expr, Macro)

data Desc = forall a. Desc a Expr

data Ctx = Show Expr => Ctx Expr

desc :: Macro (Desc -> Expr)
macro desc _x = 1

ctx :: Macro (Ctx -> Expr)
macro ctx _x = 1
