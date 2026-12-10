module A where

import B (f)

data T = T

g :: T
g = f T
