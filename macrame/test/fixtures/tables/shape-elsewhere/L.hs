-- A macro whose sort names a shape of T.
module L (describe) where

import Macrame (Expr, Macro)
import T (Desc (..))

describe :: Macro (Desc -> Expr)
macro describe (Desc c v) = c v
