-- Metadata on the argument stays on the type name; metadata on the use
-- stays on the result.
module Metadata where

import Macrame

data Meta = Tagged

keep :: Macro (DataDesc -> Expr)
macro keep (DataDesc (_ :@ Tagged) _) = True
macro keep _ = False

pick :: Macro (DataDesc -> Expr)
macro pick (_ :@ Tagged) = True
macro pick _ = False

data User = User { userName :: String }

kept :: Bool
kept = expand keep (expand descOf (User :@ Tagged))

notKept :: Bool
notKept = expand keep (expand descOf User)

picked :: Bool
picked = expand pick (expand descOf User :@ Tagged)
