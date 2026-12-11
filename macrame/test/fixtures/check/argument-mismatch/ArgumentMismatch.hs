{-# LANGUAGE TemplateHaskellQuotes #-}

-- Arguments that don't have the sort of their parameter.
module ArgumentMismatch where

import Macrame

data RecordDesc = Record Con [Field]

data Other = Sum Con [Expr]

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

answer :: Macro Expr
macro answer = 42

allOf :: Macro ([Expr] -> Expr)
macro allOf _xs = 1

typeOf :: Macro ((Expr ::: Ty) -> Ty)
macro typeOf (_x :: t) = t

record :: Macro (RecordDesc -> Decls)
macro record _d = [d| |]

def :: Macro (Var -> Ty -> Expr -> Decls)
macro def _v _t _e = [d| |]

enum :: Macro (Con -> [Con] -> Decls)
macro enum _c _cs = [d| |]

greet :: Macro (Str -> Expr)
macro greet _s = 1

f :: Macro (Expr -> Expr)
macro f x = x

counter :: Macro (Var -> Decls)
macro counter _name = [d| |]

a1 = expand swap (1, 2, 3)

v :: expand typeOf x
v = 1

a2 = expand greet 1

a3 = expand f (expand counter foo)

a4 = expand allOf (1 : x)

a5 = expand allOf (1 : expand answer)

expand record (Sum T [])

expand def Foo Int 1

expand def (+) Int 1

expand enum foo []

expand record (expand answer)
