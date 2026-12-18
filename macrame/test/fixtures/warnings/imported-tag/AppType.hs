-- The import of Tags is used only by a tag in a type argument.
module AppType (y) where

import Lib (ty)
import Tags (Meta (Opt))

y :: expand ty (Int :@ Opt)
y = 1
