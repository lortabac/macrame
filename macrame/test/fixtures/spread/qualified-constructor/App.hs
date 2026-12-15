-- A qualified constructor name cannot be declared.
module App where

import Lib (sumType)
import qualified Prelude as L
import Macrame (Constr (..))

expand sumType T [PosCon L.A []]
