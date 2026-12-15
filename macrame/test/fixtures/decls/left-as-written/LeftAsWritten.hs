{-# LANGUAGE TemplateHaskell #-}

-- A declaration macro with a loop can't be expanded yet: its line
-- stays, and GHC reports it. With TemplateHaskell, GHC renames
-- the code before the line first: the names of its segment are not
-- compared, or the tag after the line would be a false mismatch.
module LeftAsWritten where

import Macrame

later :: Macro (Var -> Decls)
macro later v = [d|
    v :: Int
    v = sum (each [ 1 | _ <- [()] ])
  |]
  -- Loops are skipped, so this clause is not read and the use below is
  -- left as written.

tagged :: Macro (Expr -> Expr)
macro tagged x = x

expand later a

w :: Int
w = expand tagged (1 :@ Opt)

data Meta = Opt
