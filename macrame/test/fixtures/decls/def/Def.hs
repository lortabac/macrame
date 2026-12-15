{-# LANGUAGE TemplateHaskellQuotes #-}

-- A name, a type and an expression, each put in its hole.
module Def where

import Macrame

def :: Macro (Var -> Ty -> Expr -> Decls)
macro def name ty val = [d|
    name :: ty
    name = val
  |]

expand def limit Int (2 * 21)

twice :: Int
twice = limit + limit
