-- A macro whose result is a name: a type or a constructor, by where it
-- is used.
module Lib (t) where

import Macrame (Con, Macro)

data User = User

t :: Macro Con
macro t = User
