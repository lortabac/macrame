-- No Map here, and an insert of App's own.
module App (m, insert) where

import Lib (add)

insert :: Int
insert = 0

m = expand add (1 :: Int) mempty
