-- Sort errors of descOf uses come from the ordinary check. The first
-- and third uses stand in a consumer, so only the argument is wrong.
module SortErrors where

import Macrame

data User = User

swap :: Int
swap = 0

size :: Macro (DataDesc -> Expr)
macro size _ = 0

e1 :: Int
e1 = expand size (expand descOf swap)

e2 :: Int
e2 = expand descOf

e3 :: Int
e3 = expand size (expand descOf 1)

e4 :: expand descOf User
e4 = 0

expand descOf User
