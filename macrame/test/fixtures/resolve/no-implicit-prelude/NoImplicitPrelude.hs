{-# LANGUAGE NoImplicitPrelude #-}

module NoImplicitPrelude where

import Macrame (Expr, Macro)
import Prelude (Int)

x :: Int
x = 1

notImported :: Macro Expr

macro notImported = (Just, Prelude.Just)
