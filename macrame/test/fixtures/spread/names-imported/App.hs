-- Spread names mean what they mean in the module that wrote them,
-- in an expression and in a type.
module App where

import Lib (total, totalLambda, ty, value)
import Lib qualified

data P = P

one, two :: String
one = "1"
two = "2"

a :: [Int]
a = expand total

b :: Int -> [Int]
b = expand totalLambda

c :: Maybe Lib.P
c = expand value

d :: expand ty
d = Just Lib.P
