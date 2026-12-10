{-# LANGUAGE TemplateHaskellQuotes #-}

-- A tag whose type has a Decls field.
module DeclsInTag where

import Macrame (Decls, Expr, Macro, Ty)

data Meta = Gen Decls

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

expression = expand f (x :@ Gen)

inType :: expand g (Int :@ Gen)
inType = 1
