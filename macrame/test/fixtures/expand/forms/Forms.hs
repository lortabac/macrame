{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RequiredTypeArguments #-}

-- What the writer gives must compile: each form here reaches GHC.
module Forms where

import Macrame (Con, Expr, Macro, Str, Var)
import qualified Prelude as P
import Prelude (Bool (..), Int, Maybe (..), String)

data Meta = Opt

-- Built-in syntax: (), [] and (:).
unitM :: Macro Expr
macro unitM = ()

emptyM :: Macro Expr
macro emptyM = []

consOf :: Macro (Expr -> Expr -> Expr)
macro consOf x xs = x : xs

u :: ()
u = expand unitM

e :: [Int]
e = expand emptyM

ys :: [Int]
ys = [2]

cs :: [Int]
cs = expand consOf 1 ys

-- Names and strings in patterns and operators.
isLit :: Macro (Str -> Expr)
macro isLit s = \case s -> True; _ -> False

isCon :: Macro (Con -> Expr)
macro isCon C = \case C -> True; _ -> False

inf :: Macro (Var -> Expr)
macro inf f = 1 `f` 2

l :: String -> Bool
l = expand isLit "a"

n :: Maybe Int -> Bool
n = expand isCon Nothing

m :: Int
m = expand inf P.max

-- A type form, dropped by the body.
drop1 :: Macro (Expr -> Expr)
macro drop1 _x = 0

t :: Int
t = expand drop1 (type (Maybe Int))

-- A macro passed by name, used after expand in a body.
double :: Macro (Expr -> Expr)
macro double x = x P.* 2

applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x f = expand f x

k :: Int
k = expand applyTo 3 double

-- Metadata is erased.
idE :: Macro (Expr -> Expr)
macro idE x = x

one :: Int
one = 1

o :: Int
o = expand idE (one :@ Opt)
