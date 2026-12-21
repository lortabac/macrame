{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- r.f and #f keep the name as text: the head variable f is not
-- substituted there, so it is unused.
module TextNames where

import GHC.OverloadedLabels (IsLabel (..))
import Macrame

data T = T {f :: Int, g :: Int}

newtype L = L Int

instance IsLabel "f" L where
  fromLabel = L 1

getter :: Macro (Var -> Expr)
macro getter f = \r -> r.f

label :: Macro (Var -> Expr)
macro label f = #f

x :: Int
x = (expand getter g) (T 1 2)

y :: L
y = expand label g
