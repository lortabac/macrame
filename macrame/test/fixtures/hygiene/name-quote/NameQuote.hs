{-# LANGUAGE TemplateHaskellQuotes #-}

-- A name quote is a use. Here it names a definition of the body, which
-- is not a local binder; the parameter next to it is.
module NameQuote where

import Macrame

named :: Macro (Var -> Decls)
macro named v = [d|
    f :: Int
    f = 1

    v :: Int -> String
    v x = show 'f ++ show x
  |]

expand named describe
