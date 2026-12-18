-- Case 1: the description's module generates User itself.
module DescA (userA) where

import Gen
import Macrame (Macro)

userA :: Macro RecordDesc
macro userA = Record User [nameA :: String]

expand record (expand userA)
