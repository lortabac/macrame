-- Uses a generated name that its module does not export.
module App where

import Lib

clicks :: Clicks
clicks = incClicks (Clicks 0)
