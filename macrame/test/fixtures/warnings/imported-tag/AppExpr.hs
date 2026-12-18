-- The import of Tags is used only by a tag in an expression argument.
module AppExpr (x) where

import Lib (plain)
import Tags (Meta (Opt))

x :: Int
x = expand plain (1 :@ Opt)
