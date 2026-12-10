{-# LANGUAGE TemplateHaskellQuotes #-}

-- Tags whose type can't be a shape.
module MalformedShapeTag where

import Macrame (Expr, Macro, Ty)

data Record = Record {field :: Expr}

data Meta = Key Int

data Strict = Strict !Expr

data Inner a = Inner a

data Outer = K (Inner Expr)

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

imported = expand f (x :@ Just 1)

record = expand f (x :@ Record)

notASort = expand f (x :@ Key)

strict = expand f (x :@ Strict)

nested = expand f (x :@ K)

inType :: expand g (Int :@ Record)
inType = 1

data Fun = Fun (Expr -> Expr)

fun = expand f (x :@ Fun)
