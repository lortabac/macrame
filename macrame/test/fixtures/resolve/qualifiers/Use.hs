module Use where

import Macrame (Expr, Macro)
import qualified Q1 as Q
import Q2 as B
import qualified Q3
import qualified Q4 as R
import qualified Q5 as R

absent :: Macro Expr

macro absent = (C, Q1.C, F, G, B.C, Q3.E)

values = (Q.C, Q.D, E, B.E, Q3.F, R.G, R.H)
