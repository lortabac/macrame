-- A shape, in a module of its own.
module T (Desc (..)) where

import Macrame (Con, Expr)

data Desc = Desc Con Expr
