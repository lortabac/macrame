-- A shape reached only through the result of a macro.
module Lib (Item (..), items) where

import Macrame

data Item = Item Con Expr

items :: Macro [Item]
macro items = [Item One 1, Item Two 2]
