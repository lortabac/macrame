-- The use in Lib's clause is written over several lines.
module App (bad) where

import Lib (checked)

accountId :: Int
accountId = 1

bad :: Int
bad = expand checked accountId
