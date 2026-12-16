{-# LANGUAGE TemplateHaskell #-}

-- A declaration macro whose body names a suspended macro can't be
-- expanded: its line stays, and GHC reports it. With TemplateHaskell,
-- GHC renames the code before the line first: the names of its segment
-- are not compared, or the tag after the line would be a false
-- mismatch.
module LeftAsWritten where

import Macrame

later :: Macro (Var -> Decls)
macro later v = [d|
    v :: Int
    v = expand broken 1
  |]
  -- broken is suspended, so later is too, and the use below is left as
  -- written.

tagged :: Macro (Expr -> Expr)
macro tagged x = x

expand later a

w :: Int
w = expand tagged (1 :@ Opt)

data Meta = Opt

broken :: Macro (Expr -> Nope)
macro broken x = x
