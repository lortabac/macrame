-- 'show' of a chain of operations, and string placeholders passed on.
module JsonKey where

import Macrame

jsonKey :: Macro (Con -> Var -> Str)
macro jsonKey ty field = key
  where key = show (uncapitalize (dropPrefix (uncapitalize ty) field))

k1 :: String
k1 = expand jsonKey User userName

-- A lowercase variable at Con, in a name expression.
keyOf :: Macro (Con -> Var -> Str)
macro keyOf ty f = expand jsonKey ty f

k2 :: String
k2 = expand keyOf Account accountId

greet :: Macro (Str -> Expr)
macro greet s = "Hello, " ++ s

hello :: Macro (Var -> Expr)
macro hello field = expand greet label
  where
    label = show field

h :: String
h = expand hello world

-- The text of a built-in constructor, as a string.
keyS :: Macro (Con -> Str)
macro keyS ty = key
  where key = show ty

k3 :: String
k3 = expand keyS (,)
