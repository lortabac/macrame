-- The binders of a clause of another module are known too.
module Use (bad) where

import Lib (letIn)
import qualified Prelude as P
import Prelude (Int)

bad :: Int
bad = expand letIn P.id
