-- Named comes from one use, its instance from another.
module App (Named (..), A (..)) where

import Lib (instanceOf, named)

data A = A

expand named

expand instanceOf A
