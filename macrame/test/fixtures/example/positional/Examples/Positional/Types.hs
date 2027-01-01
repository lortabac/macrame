{-# LANGUAGE FieldSelectors #-}

-- | Types, and the functions the consumers make for them. FieldSelectors:
-- the examples suite turns them off, and renderShape uses them.
module Examples.Positional.Types where

import Examples.Positional.Consumers (bump, equal, render)
import Macrame (descOf)

data Shape = Circle Double | Rect { width, height :: Double } | Empty

expand render (expand descOf Shape)

-- One constructor: equal adds no last equation.
data P = P Int Bool

expand equal (expand descOf P)
expand bump (expand descOf P)

-- Several constructors.
data Move = Stay | Step Int | Jump Int Char Int

expand equal (expand descOf Move)
expand bump (expand descOf Move)
