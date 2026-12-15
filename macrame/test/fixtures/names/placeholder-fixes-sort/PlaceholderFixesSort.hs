-- A string placeholder fixes a sort variable, like a head variable.
module PlaceholderFixesSort where

import Macrame

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo x f = expand f x

greet :: Macro (Str -> Expr)
macro greet s = "Hello, " ++ s

hello :: Macro (Var -> Expr)
macro hello f = expand applyTo label greet
  where label = show f

h :: String
h = expand hello world
