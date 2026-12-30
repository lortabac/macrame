{-# LANGUAGE TemplateHaskellQuotes #-}

-- Macros with a Spread in a pattern, used from another module.
module Lib (Pos (..), fields, perConstructor) where

import Macrame

data Pos = Pos Con [Ty]

fields :: Macro (Pos -> Expr)
macro fields (Pos C tys) = \(C (Spread xs)) -> 1
  where xs = freshLocals tys

perConstructor :: Macro (Var -> Ty -> [Pos] -> Decls)
macro perConstructor f t cons = [d|
    f :: t -> Int
    each f (C (Spread xs)) | Pos C tys <- cons, let xs = freshLocals tys = 1
  |]
