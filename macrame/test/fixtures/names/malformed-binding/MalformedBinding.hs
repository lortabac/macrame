-- Where items that are not name bindings, and name expressions out of
-- the grammar.
module MalformedBinding where

import Macrame

m1 :: Macro (Var -> Var)
macro m1 x = p
  where
    p :: String
    p = x

m2 :: Macro (Var -> Var)
macro m2 x = x
  where f a = "a"

m3 :: Macro (Var -> Var)
macro m3 x = n
  where n = 1

m4 :: Macro (Var -> Var)
macro m4 x = p
  where p | True = x

m5 :: Macro (Var -> Var)
macro m5 x = a
  where (a, b) = (x, "b")

m6 :: Macro (Var -> Var)
macro m6 x = p
  where
    p = q
      where q = x

m7 :: Macro (Var -> Var)
macro m7 x = p
  where !p = x

m8 :: Macro (Var -> Var)
macro m8 x = x
  where (+++) = "a"

m9 :: Macro (Var -> Var)
macro m9 x = p
  where p = M.x

m10 :: Macro (Var -> Var)
macro m10 name = p
  where p = nmae

m11 :: Macro (Var -> Var)
macro m11 x = p
  where p = "a" ++ show x

m12 :: Macro (Var -> Var)
macro m12 x = p
  where p = capitalize x x

m13 :: Macro (Var -> Var)
macro m13 x = p
  where p = dropPrefix "a"

m14 :: Macro (Var -> Var)
macro m14 x = p
  where p = (++ x)

m15 :: Macro (Var -> Var)
macro m15 x = p
  where p = (++) "a" x

m16 :: Macro (Var -> Var)
macro m16 x = p
  where p = expand other x
