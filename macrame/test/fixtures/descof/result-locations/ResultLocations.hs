-- The names of the result are at the type name: GHC's error about one
-- of them points there.
module ResultLocations where

import Macrame

firstLabel :: Macro (DataDesc -> Expr)
macro firstLabel (DataDesc _ [RecCon _ ((f :: _) : _)]) = f

data User = User { userName :: String }

n :: Int
n = expand firstLabel (expand descOf User)
