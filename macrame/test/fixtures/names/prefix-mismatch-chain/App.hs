-- The chain: labelled, in the body of checked, used here.
module App where

import Lib (checked)

accountId :: String
accountId = "A1"

d :: (String, String)
d = expand checked accountId
