{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- The keyword type makes a type argument, alone and in a list.
module DefTypeKeyword where

import Macrame

def :: Macro (Var -> Ty -> Expr -> Decls)

macro def name ty val =
  [d|
    name :: ty
    name = val
    |]

tupleOf :: Macro ([Ty] -> Ty)

macro tupleOf [a, b] = [t| (a, b) |]
macro tupleOf _ = [t| () |]

expand def limit (type (Maybe Int)) Nothing

expand def both (expand tupleOf [type (Maybe Int), Bool]) (Nothing, True)
