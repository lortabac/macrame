{-# LANGUAGE TemplateHaskellQuotes #-}

-- A where part and a loop let use the names of Helpers: that does not
-- use its import.
module App where

import Helpers (label, short)
import Macrame

accessors :: Macro (Var -> [Var] -> Decls)
macro accessors prefix fields = [d|
    each [ getter :: Int
         | f <- fields
         , let short = dropPrefix prefix f
         , let getter = label ++ capitalize short ]
    each getter
      | f <- fields
      , let short = dropPrefix prefix f
      , let getter = label ++ capitalize short
      = 0
  |]
  where
    label = "get"

expand accessors user [userName, userAge]
