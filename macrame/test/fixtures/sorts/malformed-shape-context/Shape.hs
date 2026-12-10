{-# LANGUAGE DatatypeContexts #-}
{-# OPTIONS_GHC -Wno-deprecated-flags #-}

module Shape where

import Macrame (Expr)

data (Show Int) => Desc = Desc Expr
