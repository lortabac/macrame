-- A qualified import: no warning.
module Qualified (q) where

import qualified Ops

q :: Ops.P
q = 1 Ops.:@ 2
