{-# LANGUAGE TemplateHaskellQuotes #-}

-- A loop over an empty list leaves nothing: a signature whose only
-- equation is a loop is left alone, and GHC reports it.
module BareSignature where

import Macrame

values :: Macro ([Var] -> Decls)
macro values vs = [d|
    g :: Int
    each g | _v <- vs = 1
  |]

expand values []
