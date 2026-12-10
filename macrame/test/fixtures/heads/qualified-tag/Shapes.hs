-- A shape, in a module without macros.
module Shapes where

import Macrame (Con, Field)

data RecordDesc = Record Con [Field]
