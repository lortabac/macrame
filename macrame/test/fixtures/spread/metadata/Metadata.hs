-- Metadata on the elements of a spread is erased; metadata on the
-- list is ignored.
module Metadata where

import Macrame

data Tag = Note

tagged :: Macro ([Expr] -> Expr)
macro tagged xs = [spread xs]

onList :: Macro ([Expr] -> Expr)
macro onList xs = [spread (xs :@ Note)]

a :: [Int]
a = expand tagged [1 :@ Note, 2]

b :: [Int]
b = expand onList [3]
