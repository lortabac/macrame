-- Names spread into a list that goes on to another macro still mean
-- what they mean in the module that wrote them.
module App where

import Lib (ty, value, viaArgument, viaBody, viaGenerator)
import Lib qualified

data P = P

one, two :: String
one = "1"
two = "2"

a, b, c :: [Int]
a = expand viaArgument
b = expand viaGenerator
c = expand viaBody

d :: [Lib.P]
d = expand value

e :: expand ty
e Lib.P = 1
