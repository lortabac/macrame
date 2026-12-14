-- describe reaches the shape of T only through the body of wrap.
module L (describe) where

import Macrame (Expr, Macro)
import T (Desc (..))

wrap :: Macro (Desc -> Expr)
macro wrap (Desc c v) = c v

describe :: Macro (Expr -> Expr)
macro describe x = expand wrap (Desc Just x)
