-- id here is Prelude's.
module Desc (item) where

import Gen
import Macrame (Macro)

item :: Macro RecordDesc
macro item = Record Item [id :: Int]
