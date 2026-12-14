-- The error is in a clause of Lib, which expands a macro of Helper.
-- App doesn't import Helper: its table is reached through Lib's.
module App (bad) where

import Lib (checked)

accountId :: Int
accountId = 1

bad :: Int
bad = expand checked accountId
