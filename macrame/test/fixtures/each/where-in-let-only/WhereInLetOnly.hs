{-# LANGUAGE TemplateHaskellQuotes #-}

-- A placeholder of the where part used only in lets of loops is used
-- only by other bindings: it can hold any text.
module WhereInLetOnly where

import Macrame

named :: Macro ([Var] -> Decls)
macro named vs = [d|
    each [ name :: Int | v <- vs, let name = v ++ capitalize word ]
    each name | v <- vs, let name = v ++ capitalize word = 1
  |]
  where
    word = "type"

expand named [one, two]
