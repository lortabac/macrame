{-# LANGUAGE TemplateHaskellQuotes #-}

module MixedKinds where

import Macrame (Expr, Macro)

f :: Macro (Expr -> Expr)
macro f 1 = 1
macro f x = [d| |]

g :: Macro (Expr -> Expr)
macro g 1 = [t| Int |]
macro g x = x
