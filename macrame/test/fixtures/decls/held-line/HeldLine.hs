{-# LANGUAGE TemplateHaskell #-}

-- A declaration macro whose body expands a suspended macro is
-- suspended too: its line is dropped, and GHC reports the signature.
-- With TemplateHaskell on, the names of the module are still compared.
module HeldLine where

import Macrame

later :: Macro (Var -> Decls)
macro later v = [d|
    v :: Int
    v = expand broken 1
  |]
  -- broken is suspended, so later is too, and the use below is
  -- dropped.

tagged :: Macro (Expr -> Expr)
macro tagged x = x

expand later a

w :: Int
w = expand tagged (1 :@ Opt)

data Meta = Opt

broken :: Macro (Expr -> Nope)
macro broken x = x
