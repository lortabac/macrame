-- None of the names of the body is in scope here.
module App (check) where

import Lib (assertEq)
import Prelude hiding (pure, show, (==))

check :: IO ()
check = expand assertEq (1 :: Int) (2 :: Int)
