module App where

import Lib
import Macrame

data Shape = Circle Double | Rect { width, height :: Double } | Empty

expand render (expand descOf Shape)
