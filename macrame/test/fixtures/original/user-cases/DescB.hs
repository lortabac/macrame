-- Case 2: no User in scope here.
module DescB (userB) where

import Gen
import Macrame (Macro)

userB :: Macro RecordDesc
macro userB = Record User [nameB :: String]
