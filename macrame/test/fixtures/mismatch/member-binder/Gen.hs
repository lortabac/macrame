{-# LANGUAGE TemplateHaskellQuotes #-}

-- Instances of a class, with the method binder in code or from a
-- name.
module Gen (RecordDesc (..), Named (..), record, named, namedVia) where

import Macrame

data RecordDesc = Record Con [Field]

class Named a where
  name :: a -> String

record :: Macro (RecordDesc -> Decls)
macro record (Record T fs) = [d| data T = T {spread :: fs} |]

named :: Macro (RecordDesc -> Decls)
macro named (Record T _) = [d|
    instance Named T where
      name _ = "t"
  |]

instanceOf :: Macro (Con -> Var -> Decls)
macro instanceOf T m = [d|
    instance Named T where
      m _ = "t"
  |]

namedVia :: Macro (RecordDesc -> Decls)
macro namedVia (Record T _) = [d|
    expand instanceOf T name
  |]
