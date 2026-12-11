{-# LANGUAGE TemplateHaskellQuotes #-}

-- Tags with the wrong number of fields, at a shape and as metadata.
module WrongFieldCount where

import Macrame

data RecordDesc = Record Con [Field]

data Meta = Key Str

f :: Macro (Expr -> Expr)
macro f x = x

record :: Macro (RecordDesc -> Decls)
macro record _d = [d| |]

y = expand f (x :@ Key)

expand record (Record T)
