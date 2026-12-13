-- Uses a macro of L with a tag of T. The imports serve only the macro:
-- marking them used is a later task.
module U (d) where

import L (describe)
import T (Desc (..))

d :: Maybe Int
d = expand describe (Desc Just 1)
