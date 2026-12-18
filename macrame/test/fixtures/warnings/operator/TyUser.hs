-- Gets the type (:@).
module TyUser (t) where

import TyOps

t :: Int :@ Bool
t = (1, True)
