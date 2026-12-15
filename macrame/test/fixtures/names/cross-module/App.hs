-- The built names land here, and are resolved here.
module App where

import Lib (counter, labelled)
import qualified Lib as L

expand counter clicks

start :: Clicks
start = incClicks (Clicks 0)

userName :: String
userName = "Ann"

d :: (String, String)
d = expand labelled userName

getSize :: Int -> Int
getSize = (+ 1)

got :: Int
got = (expand L.getter size) 1
