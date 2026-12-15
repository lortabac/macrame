{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type macro with a Field argument, written in a type and in an
-- expression. Here the use that gives a type stands in the expression
-- as an argument at a Ty parameter.
module FieldType where

import Macrame

data FieldMeta = Optional

def :: Macro (Var -> Ty -> Expr -> Decls)

macro def name ty val =
  [d|
    name :: ty
    name = val
    |]

fieldType :: Macro (Field -> Ty)

macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t) = [t| t |]

a :: expand fieldType (userAge :@ Optional :: Int)
a = Nothing

b :: expand fieldType (userAge :: Int)
b = 0

expand def limit (expand fieldType (limit :@ Optional :: Int)) Nothing

expand def limit2 (expand fieldType (limit2 :: Int)) 0
