{-# LANGUAGE TemplateHaskellQuotes #-}

-- A name the use itself defines is left alone.
module DefinedByUse where

import Macrame

mkId :: Macro (Var -> Decls)
macro mkId v = [d|
    id :: Int -> Int
    id x = x

    g :: Int -> Int
    g v = id
  |]

expand mkId id
