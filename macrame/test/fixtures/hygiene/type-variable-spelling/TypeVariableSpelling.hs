-- Without RequiredTypeArguments a type variable can't be a term
-- binder: a and the type variable a of f's signature are unrelated,
-- and a is renamed. The user's a is not captured.
module TypeVariableSpelling where

import Macrame

m :: Macro (Expr -> Expr)
macro m x = (\a -> let f :: a -> a; f = id in f a + x) 1

a :: Int
a = 100

n :: Int
n = expand m a
