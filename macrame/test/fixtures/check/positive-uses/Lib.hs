{-# LANGUAGE TemplateHaskellQuotes #-}
-- The macros of Use.
module Lib where
import Macrame (Con, Decls, Expr, Macro, Str, Ty, Var, (:::))
data RecordDesc = Record Con [FieldDesc]
data FieldDesc = Field Var Ty
data Meta = Opt | Key Str
answer :: Macro Expr
macro answer = 42
f :: Macro (Expr -> Expr)
macro f x = x
g :: Macro (Ty -> Ty)
macro g t = [t| Maybe t |]
k :: Macro (Expr -> Ty)
macro k _e = [t| Int |]
swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)
allOf :: Macro ([Expr] -> Expr)
macro allOf _xs = True
tailOf :: Macro (Expr -> [Expr])
macro tailOf x = [x]
unitArg :: Macro (() -> Expr)
macro unitArg () = 0
firstOf :: Macro ((Expr ::: Ty) -> Expr)
macro firstOf (e :: _t) = e
typeOf :: Macro ((Expr ::: Ty) -> Ty)
macro typeOf (_ :: t) = [t| t |]
describe :: Macro (RecordDesc -> Expr)
macro describe _d = 0
recordTy :: Macro (RecordDesc -> Ty)
macro recordTy _d = [t| Int |]
user :: Macro RecordDesc
macro user = Record User []
greet :: Macro (Str -> Expr)
macro greet s = s
named :: Macro (Var -> Expr)
macro named v = v
conTy :: Macro (Con -> Ty)
macro conTy c = [t| c |]
applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x m = expand m x
counter :: Macro (Var -> Decls)
macro counter name = [d|
  name :: Int
  name = 0
  |]
enum :: Macro (Con -> [Con] -> Decls)
macro enum _c _cs = [d| |]
tagged :: Macro (Expr -> Expr)
macro tagged x = x
applyPoly :: Macro (a -> Macro (a -> b) -> b)
macro applyPoly x k = expand k x
samePoly :: Macro (a -> a)
macro samePoly x = x
pairPoly :: Macro (a -> (a, a))
macro pairPoly x = (x, x)
