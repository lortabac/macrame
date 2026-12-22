-- A use as the whole head of an instance declaration: the renamer
-- accepts the stand-in even there.
module WholeInstanceHead where

import Macrame

t :: Macro (Ty -> Tyy)
macro t a = a

instance expand t Int
