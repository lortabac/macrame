{-# OPTIONS_GHC -fclear-plugins #-}

-- | A module compiled without the plugin: a shape, and a macro of
-- another module, re-exported.
module Examples.Shapes (Pair (..), swap) where

import Examples.Lib (swap)
import Macrame (Expr)

-- | Two expressions.
data Pair = Pair Expr Expr
