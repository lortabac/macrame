-- Hides (:@): no warning.
module Hidden (h) where

import Ops hiding ((:@))

h :: P -> Int
h _ = 0
