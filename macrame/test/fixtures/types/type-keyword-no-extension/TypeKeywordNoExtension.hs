{-# LANGUAGE TemplateHaskellQuotes #-}

-- Like def-type-keyword, without ExplicitNamespaces. On 9.10 the
-- parser records an error and the plugin stays silent. On 9.12 and
-- later the module compiles.
module TypeKeywordNoExtension where

import Macrame

def :: Macro (Var -> Ty -> Expr -> Decls)

macro def name ty val =
  [d|
    name :: ty
    name = val
    |]

expand def limit (type (Maybe Int)) Nothing
