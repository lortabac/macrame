-- An explicit import of Prelude cancels the implicit one.
module PreludeExplicit where

import Macrame (Expr, Macro)
import qualified Prelude as P

x :: P.Maybe P.Int
x = P.Just 1

notImplicit :: Macro Expr

macro notImplicit = (Just, Prelude.Just)
