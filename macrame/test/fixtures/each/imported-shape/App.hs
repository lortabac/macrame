{-# OPTIONS_GHC -Wno-unused-imports #-}

-- A generator over a shape with one tag, which this module meets only
-- through the result of an imported macro: its pattern can't fail. The
-- import is used only by the clause, so GHC warns about it.
module App where

import Lib (Item (..), items)
import Macrame

values :: Macro Expr
macro values = each [ (label, v) | Item C v <- expand items, let label = show C ]

pairs :: [(String, Int)]
pairs = expand values
