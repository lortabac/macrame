-- The metadata of a name stays on it when its list is spread into a
-- list of expressions. Metadata on the list is ignored.
module ListNamesMetadata where

import Macrame

data Tag = Note

one, two :: Int
one = 1
two = 2

negated :: Macro ([Expr] -> Expr)
macro negated [] = []
macro negated ((x :@ Note) : xs) = negate x : expand negated xs
macro negated (x : xs) = x : expand negated xs

plain :: Macro ([Var] -> Expr)
macro plain vars = expand negated [spread vars]

onList :: Macro ([Var] -> Expr)
macro onList vars = expand negated [spread (vars :@ Note)]

a :: [Int]
a = expand plain [one :@ Note, two]

b :: [Int]
b = expand onList [one, two]
