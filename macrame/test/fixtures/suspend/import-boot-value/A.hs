module A where

import B (foo)
import Macrame

data T = T

y :: Int
y = expand foo 1
