{-# LANGUAGE TemplateHaskell #-}

-- An unexported macro defined after a splice, used by the module's own
-- code. It is kept from the first group, before GHC sees it.
module App (x) where

import Macrame (Expr, Macro)

$(pure [])

late :: Macro Expr
macro late = 1

x :: Int
x = expand late
