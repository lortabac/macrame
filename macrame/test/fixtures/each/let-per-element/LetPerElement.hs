{-# LANGUAGE TemplateHaskellQuotes #-}

-- A let of a loop takes one value per element. It uses a loop
-- variable, a placeholder of the where part and an earlier let, and
-- its placeholder names the function of each copy.
module LetPerElement where

import Macrame

accessors :: Macro (Var -> [Var] -> Decls)
macro accessors prefix fields = [d|
    each [ getter :: Int
         | f <- fields
         , let short = dropPrefix prefix f
         , let getter = base ++ capitalize short ]
    each getter
      | f <- fields
      , let short = dropPrefix prefix f
      , let getter = base ++ capitalize short
      = 0
  |]
  where
    base = "get"

expand accessors user [userName, userAge]
