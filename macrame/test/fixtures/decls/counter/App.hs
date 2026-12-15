-- Uses of a declaration macro, unqualified and qualified.
module App where

import Lib (counter)
import qualified Lib as L

expand counter Clicks incClicks

expand L.counter Taps incTaps

clicks :: Clicks
clicks = incClicks (Clicks 0)

taps :: Taps
taps = incTaps (Taps 1)
