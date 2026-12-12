{-# LANGUAGE ExplicitNamespaces, RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
-- Every row of the reading and hole tables that is checked today, in
-- bodies. No message, even with -Werror.
module PositiveBodies where
import Macrame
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
tailOf :: Macro (Expr -> [Expr])
macro tailOf x = [x]
counter :: Macro (Var -> Decls)
macro counter name = [d|
  name :: Int
  name = 0
  |]
consVar :: Macro (Expr -> [Expr] -> [Expr])
macro consVar g gs = g : gs
consUse :: Macro (Expr -> Expr -> [Expr])
macro consUse x y = x : expand tailOf y
listChain :: Macro (Expr -> [Expr])
macro listChain x = x : [x]
nilChain :: Macro (Expr -> [Expr])
macro nilChain x = x : x : []
pair :: Macro (Expr -> (Expr, Ty))
macro pair x = (x, Int)
unit :: Macro ()
macro unit = ()
annotate :: Macro (Var -> (Var ::: Ty))
macro annotate v = (v :: Int)
user :: Macro RecordDesc
macro user = Record User [Field name String, Field age (type (Maybe Int))]
fieldOf :: Macro (Var -> Ty -> FieldDesc)
macro fieldOf v t = Field v t
swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)
varName :: Macro Var
macro varName = foo
qualifiedVar :: Macro Var
macro qualifiedVar = Prelude.id
conName :: Macro Con
macro conName = Foo
greeting :: Macro Str
macro greeting = "hello"
chosen :: Macro (Macro (Expr -> Expr))
macro chosen = f
applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x m = expand m x
relay :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro relay x m = expand applyTo x m
twice :: Macro Expr
macro twice = expand applyTo 1 f
sameList :: Macro ([Expr] -> [Expr])
macro sameList xs = xs
userAgain :: Macro RecordDesc
macro userAgain = expand user
nested :: Macro Expr
macro nested = expand f (expand answer)
parts :: Macro [Expr]
macro parts = [expand answer, 2]
fields :: Macro RecordDesc
macro fields = Record User [expand fieldOf name Int]
tagged :: Macro (Expr -> Expr)
macro tagged x = x :@ Key "k"
named :: Macro (Var -> Expr)
macro named v = expand f v
inType :: Macro (Expr -> Ty)
macro inType e = [t| (expand k 3, expand k "s", expand k x, expand k e) |]
exprHoles :: Macro (Expr -> Var -> Con -> Str -> Expr)
macro exprHoles e v c s = (e, v, c, s)
typeHoles :: Macro (Ty -> Var -> Con -> Ty)
macro typeHoles t v C = [t| Either t (v, C) |]
typePlaces :: Macro (Var -> Ty -> Decls)
macro typePlaces name ty = [d|
  name :: ty
  name = undefined
  data Box = Box ty
  instance Show ty
  |]
binders :: Macro (Var -> Var -> Var -> Var -> Var -> Decls)
macro binders name x op a lbl = [d|
  name :: forall a. a -> a
  name = \x -> case x of x -> x
  data Wrap a = Wrap {lbl :: a}
  w = Wrap {lbl = 1 `op` 2}
  h x@(Just _) = x
  |]
uppers :: Macro (Con -> Decls)
macro uppers T = [d|
  data T = T Int
  unT (T n) = n
  mk = T {}
  |]
litPat :: Macro (Str -> Expr)
macro litPat s = \y -> case y of { s -> True; _ -> False }
both :: Macro (Var -> Var -> Decls)
macro both a b = [d|
  expand counter a
  expand counter b
  |]
p :: Macro (Macro (Expr -> Expr) -> Expr)
macro p swap = expand swap 1
applyPoly :: Macro (a -> Macro (a -> b) -> b)
macro applyPoly x k = expand k x
relayPoly :: Macro (a -> Macro (a -> b) -> b)
macro relayPoly x k = expand applyPoly x k
samePoly :: Macro (a -> a)
macro samePoly x = x
pairPoly :: Macro (a -> (a, a))
macro pairPoly x = (x, x)
consPoly :: Macro (a -> [a] -> [a])
macro consPoly x xs = x : xs
viaName :: Macro Expr
macro viaName = expand applyPoly (1, 2) swap
viaVar :: Macro (Var -> Var)
macro viaVar v = expand samePoly v
viaList :: Macro (Expr -> [Expr])
macro viaList x = expand consPoly x [x, 2]
viaPart :: Macro (Expr -> (Expr, Expr))
macro viaPart x = expand pairPoly x
viaType :: Macro Ty
macro viaType = expand applyPoly Int g
callWith :: Macro (Macro (Expr -> Expr) -> Expr)
macro callWith m = expand m 1
useMacro :: Macro (a -> Macro (a -> Expr) -> Expr)
macro useMacro x k = expand k x
viaMacro :: Macro Expr
macro viaMacro = expand useMacro f callWith
inHole :: Macro (Expr -> Expr)
macro inHole x = expand f (expand samePoly x) + 1
