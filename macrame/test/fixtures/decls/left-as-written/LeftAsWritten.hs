{-# LANGUAGE TemplateHaskell #-}

-- A declaration macro with a where part can't be expanded yet: its
-- line stays, and GHC reports it. With TemplateHaskell, GHC renames
-- the code before the line first: the names of its segment are not
-- compared, or the tag after the line would be a false mismatch.
module LeftAsWritten where

import Macrame

later :: Macro (Var -> Decls)
macro later v = [d|
    v :: Int
    v = n
  |]
  where
    n = 1

tagged :: Macro (Expr -> Expr)
macro tagged x = x

expand later a

w :: Int
w = expand tagged (1 :@ Opt)

data Meta = Opt
