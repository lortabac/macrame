{-# LANGUAGE TemplateHaskell #-}

-- A declaration use whose body has a splice line, a helper defined
-- after it, a clause that refers to the helper, and a splice after the
-- last clause.
module Lib (gen, later) where

import Macrame (Decls, Expr, Macro)

gen :: Macro Decls
macro gen = [d|
    $(pure [])
  |]

expand gen

helper :: Int
helper = 1

later :: Macro Expr
macro later = helper

$(pure [])
