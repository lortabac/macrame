{-# LANGUAGE LambdaCase, TemplateHaskellQuotes #-}

-- Clauses that need extensions to parse.
module Lib (isLit, pairOf) where

import Macrame (Expr, Macro, Str, Ty)

isLit :: Macro (Str -> Expr)
macro isLit s = \case s -> True; _ -> False

pairOf :: Macro (Ty -> Ty)
macro pairOf t = [t| (t, t) |]
