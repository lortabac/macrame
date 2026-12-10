-- Names that refer to two things: the plugin and GHC both give two.
module Use where

import A1
import A2
import qualified A1 as Q
import qualified A2 as Q
import Macrame (Expr, Macro)

both :: Macro Expr

macro both = (Tag, Q.x, Q.Tag)

t1 :: T1
t1 = A1.Tag
