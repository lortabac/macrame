{-# LANGUAGE TemplateHaskellQuotes #-}

-- No clause matches a nested line: the chain, and the line quoted.
module Chain where

import Macrame

only :: Macro (Str -> Decls)
macro only "a" = [d| |]

outer :: Macro (Str -> Decls)
macro outer s = [d|
    expand only s
  |]

expand outer "b"
