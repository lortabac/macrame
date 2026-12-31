{-# LANGUAGE TemplateHaskellQuotes #-}

module Fields where

import Lib
import Macrame

data Shape = Rect Double Double

renderShape :: Shape -> String
expand renderEqs renderShape [PosCon Rect [Double, Double]]
