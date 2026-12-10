{-# LANGUAGE TemplateHaskellQuotes #-}

module KindResult where

import Macrame (Decls, Expr, Macro)

declarations :: Macro Expr
macro declarations = [d| |]

type' :: Macro (Expr -> Expr)
macro type' _x = [t| Int |]

pair :: Macro (Expr -> Expr -> Decls)
macro pair a b = (a, b)

long :: Macro Decls
macro long = someFunction withAnArgument
  andAnotherArgument (and more arguments here)

variable :: Macro (a -> a)
macro variable _x = [t| Int |]
