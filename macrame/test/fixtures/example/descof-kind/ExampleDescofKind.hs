-- A declaration with no constructors and a kind with parameters gives
-- an empty list.
module ExampleDescofKind where

import Data.Kind (Type)
import Macrame

data W :: Type -> Type

-- How many constructors.
count :: Macro (DataDesc -> Expr)
macro count (DataDesc _ []) = 0 :: Int
macro count (DataDesc _ (_ : _)) = 1

none :: Int
none = expand count (expand descOf W)
