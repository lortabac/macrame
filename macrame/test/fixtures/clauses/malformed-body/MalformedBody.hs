{-# LANGUAGE TemplateHaskellQuotes #-}

module MalformedBody where

import Macrame (Decls, Expr, Macro)

one :: Macro (Expr -> Expr)
macro one x | True = x

several :: Macro (Expr -> Expr)
macro several x
  | False = x
  | otherwise = x

decls :: Macro Decls
macro decls | True = [d| |]
