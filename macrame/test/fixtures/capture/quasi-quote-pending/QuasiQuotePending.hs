{-# LANGUAGE QuasiQuotes #-}
-- A quasi-quote runs while a capture record is pending: it compiles.
module QuasiQuotePending where

import Macrame
import PendingQuoter (decs)

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

[decs|anything|]

f :: Int
f = expand sumOf [1, 2]
