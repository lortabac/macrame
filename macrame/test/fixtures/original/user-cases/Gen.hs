{-# LANGUAGE TemplateHaskellQuotes #-}

-- A record from a description, and an instance for its type.
module Gen (RecordDesc (..), record, named, Named (..)) where

import Macrame

data RecordDesc = Record Con [Field]

class Named a where
  name :: a -> String

record :: Macro (RecordDesc -> Decls)
macro record (Record T fs) = [d| data T = T {spread :: fs} |]

named :: Macro (RecordDesc -> Decls)
macro named (Record T _) = [d|
    instance Named T where
      name _ = "named"
  |]
