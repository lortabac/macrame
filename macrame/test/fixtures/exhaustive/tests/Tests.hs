module Tests where

import Macrame

-- Tests cover nothing by themselves.
total :: Macro (Expr -> Expr)
macro total [] = 1
macro total (_x : _xs) = 1

greeting :: Macro (Str -> Expr)
macro greeting "hello" = 1

typeName :: Macro (Ty -> Expr)
macro typeName (Maybe _t) = 1
macro typeName Int = 1

data FieldMeta = Optional

parser :: Macro (Field -> Expr)
macro parser (_f :@ Optional :: _) = 1

lit :: Macro (Expr -> Expr)
macro lit _x@1 = 1
