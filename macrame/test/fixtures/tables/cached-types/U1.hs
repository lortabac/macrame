-- Uses describe, whose body names a shape of T. The import serves only
-- the macro: marking it used is a later task.
module U1 (d) where

import L (describe)

d :: Maybe Int
d = expand describe 1
