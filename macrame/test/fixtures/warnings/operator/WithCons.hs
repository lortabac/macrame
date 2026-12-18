-- Gets (:@) with the constructors of its type.
module WithCons (p) where

import Ops (P (..))

p :: P
p = 1 :@ 2
