{-# LANGUAGE TemplateHaskell #-}
-- A segment with a generated splice resolves Meta to the import. A later
-- segment declares its own Meta, which GHC accepts: no group sees both.
-- The names of the segment are compared at its last group, so Meta is
-- not ambiguous there.
module ShadowLater where

import Macrame
import ShadowLaterLib (Meta (..))

withSplice :: Macro Decls
macro withSplice = [d|
    pure []
  |]

expand withSplice

m :: Macro (Meta -> Expr)
macro m (Opt x) = x

y :: Int
y = expand m (Opt 1)

$(pure [])

data Meta = Local
