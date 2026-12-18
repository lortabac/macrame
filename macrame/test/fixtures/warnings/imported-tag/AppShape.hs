-- The second import of Tags is used only by a tag at a shape.
module AppShape (z) where

import Tags (addBoth)
import Tags (Pair (Pair))

z :: Int
z = expand addBoth (Pair 1 2)
