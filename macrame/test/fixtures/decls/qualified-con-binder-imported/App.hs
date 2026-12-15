-- A qualified name at the binder of a data declaration of another
-- module's macro: the quoted line comes from that module.
module App where

import Lib (unitType)

expand unitType M.Red
