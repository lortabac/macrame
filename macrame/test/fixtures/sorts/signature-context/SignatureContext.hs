module SignatureContext where

import Macrame (Macro)

swap :: Eq a => Macro ((a, a) -> (a, a))
macro swap (a, b) = (b, a)
