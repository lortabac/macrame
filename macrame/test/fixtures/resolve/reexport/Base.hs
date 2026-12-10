module Base (T (..), C, swap, Shape (..)) where

import Macrame (Expr, Macro)

data T = T

class C a

swap :: Macro (Expr -> Expr)

macro swap x = x

data Shape = Tag
