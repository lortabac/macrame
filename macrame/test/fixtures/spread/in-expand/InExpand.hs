{-# LANGUAGE TemplateHaskellQuotes #-}

-- A spread as a direct argument of expand: one macro per case.
module InExpand where

import Macrame

one :: Macro (Expr -> Expr)
macro one x = x

oneTy :: Macro (Ty -> Ty)
macro oneTy t = t

inExpression :: Macro ([Expr] -> Expr)
macro inExpression xs = expand one (spread xs)

inType :: Macro ([Ty] -> Ty)
macro inType tys = [t| Maybe (expand oneTy (spread tys)) |]

inCode :: Macro ([Expr] -> Expr)
macro inCode xs = \x -> expand one (spread xs)

upper :: Macro (Expr -> Expr)
macro upper x = expand one (Spread x)
