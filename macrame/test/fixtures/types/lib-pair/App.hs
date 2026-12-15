-- A qualified type macro, inside a type argument.
module App where

import Data.Map (Map)
import Data.Map qualified as Map
import Lib qualified

table :: Map String (expand Lib.pair Int)
table = Map.fromList [("a", (1, 2))]

q :: expand Lib.quad Int
q = (1, 2)
