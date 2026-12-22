{-# LANGUAGE TemplateHaskell #-}
-- The plugin resolves m's signature with the whole segment in scope, so
-- Meta is ambiguous and m is suspended. GHC's group before the
-- generated splice sees only the import, and reports nothing. The
-- plugin then reports the name itself.
module SegmentStraddle where

import Macrame
import SegmentStraddleLib (Meta (..))

withSplice :: Macro Decls
macro withSplice = [d|
    pure []
  |]

m :: Macro (Meta -> Expr)
macro m (Opt x) = x

y :: Int
y = expand m (Opt 1)

expand withSplice

data Meta = Local
