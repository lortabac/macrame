-- The error is in a clause of Lib. The use is at line 12, column 7,
-- as in the example of a chain.
module App (bad) where

import Lib (checked)

accountId :: Int
accountId = 1

-- Reported here.
bad :: Int
bad = expand checked accountId
