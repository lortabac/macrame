-- Metadata on an element of a spread of names is erased; metadata on
-- the list, or on the tail of a ':' chain, is ignored.
module NamesMetadata where

import Macrame

data Tag = Note

one, two :: Int
one = 1
two = 2

plain :: Macro ([Var] -> Expr)
macro plain vars = [0, spread vars]

onList :: Macro ([Var] -> Expr)
macro onList vars = [0, spread (vars :@ Note)]

onTail :: Macro (Var -> [Var] -> Expr)
macro onTail v vars = [0, spread (v : (vars :@ Note))]

a :: [Int]
a = expand plain [one :@ Note, two]

b :: [Int]
b = expand onList [one, two]

c :: [Int]
c = expand onTail one [two]
