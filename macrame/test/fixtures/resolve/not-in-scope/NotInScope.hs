module NotInScope where

import Macrame (Expr, Macro)
import qualified Data.Maybe as Q

nowhere :: Macro Expr

macro nowhere = (Nope, Q.nope, Q.Nope)
