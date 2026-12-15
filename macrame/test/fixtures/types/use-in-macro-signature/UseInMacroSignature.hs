{-# LANGUAGE TemplateHaskellQuotes #-}

-- A macro signature is made of sorts: a use in it is not expanded.
module UseInMacroSignature where

import Macrame

pairS :: Macro (Ty -> Ty)

macro pairS t = [t| (t, t) |]

m :: Macro (expand pairS Expr -> Expr)

macro m x = x
