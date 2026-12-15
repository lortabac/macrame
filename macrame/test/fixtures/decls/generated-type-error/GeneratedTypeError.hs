{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type error in generated declarations is reported at the use.
module GeneratedTypeError where

import Macrame

bad :: Macro Decls
macro bad = [d|
    v :: Int
    v = "s"
  |]

expand bad
