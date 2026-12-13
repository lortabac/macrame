-- A shape, and a value to edit.
module T (Desc (..), n) where

import Macrame (Con, Expr)

data Desc = Desc Con Expr

n :: Int
n = 1
