module B where

import {-# SOURCE #-} A (Desc)
import Macrame (Macro)

m :: Macro (Desc -> ())
macro m _x = ()
