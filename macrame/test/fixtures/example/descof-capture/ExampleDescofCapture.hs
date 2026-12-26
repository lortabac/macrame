-- A local variable around the use captures a name of descOf's result,
-- as it would one of a written argument. Nothing reports it.
module ExampleDescofCapture where

import Macrame

data User = User { userName :: String, userAge :: Int }

-- The first field of a one-constructor record.
firstField :: Macro (DataDesc -> Expr)
macro firstField (DataDesc _ [RecCon _ ((field :: _) : _)]) = field
macro firstField _ = undefined

-- The field means the parameter here, not the selector.
f :: String -> String
f userName = expand firstField (expand descOf User)
