{-# LANGUAGE TemplateHaskellQuotes #-}

-- A tag that two imports bring.
module AmbiguousTag where

import A
import B
import Macrame (Expr, Macro, Ty)

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

expression = expand f (x :@ Opt)

inType :: expand g (Int :@ Opt)
inType = 1
