{-# LANGUAGE TemplateHaskellQuotes #-}

-- A declaration macro whose binders come from its arguments.
module Lib (def) where

import Macrame

def :: Macro (Var -> Ty -> Expr -> Decls)
macro def name ty val = [d|
    name :: ty
    name = val
  |]
