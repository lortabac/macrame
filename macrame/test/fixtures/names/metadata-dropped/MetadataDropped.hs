{-# LANGUAGE TemplateHaskellQuotes #-}

-- The metadata of a variable is dropped in a name expression.
module MetadataDropped where

import Macrame

data Meta = Tagged

getter :: Macro (Var -> Var)
macro getter field = getField
  where getField = "get" ++ capitalize field

getSize :: Int -> Int
getSize = (+ 1)

n :: Int
n = (expand getter (size :@ Tagged)) 1

def :: Macro (Var -> Ty -> Expr -> Decls)
macro def name ty val = [d|
    name :: ty
    name = val
    defaultName :: ty
    defaultName = val
  |]
  where defaultName = "default" ++ capitalize name

expand def (limit :@ Tagged) Int 42
