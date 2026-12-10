-- A name imported directly and through a re-exporting module is one
-- entity, in its defining module.
module Use where

import Base
import Macrame (Expr, Macro)
import Re

useAll :: Macro Expr

macro useAll = (Re.swap, Base.swap, Tag, Re.Tag, Base.Tag, T, Re.T)

t :: (T, Re.T, Base.T)
t = (T, Re.T, Base.T)

constrained :: (C a, Re.C a) => a -> Shape
constrained _ = Re.Tag
