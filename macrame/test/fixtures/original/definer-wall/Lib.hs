-- Imports and definitions that only bodies use are not reported; an
-- import nothing uses still is.
module Lib (shout, joined) where

import Data.Char (toUpper)
import Data.List qualified as List
import Data.Maybe (isJust)
import Macrame (Expr, Macro)

excited :: String -> String
excited s = s ++ "!"

shout :: Macro (Expr -> Expr)
macro shout s = excited (map toUpper s)

joined :: Macro (Expr -> Expr)
macro joined xs = List.intercalate ", " xs
