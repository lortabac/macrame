{-# LANGUAGE TemplateHaskellQuotes #-}

-- A name not in scope where a macro is needed, other than as a whole
-- argument.
module UnknownAtSort where

import Macrame

data RecordDesc = Record Con [Field]

nested :: Macro (Macro Ty)
macro nested = foo

record :: Macro (RecordDesc -> Decls)
macro record _d = [d| |]

derive :: Macro ([Macro (RecordDesc -> Decls)] -> Decls)
macro derive _ms = [d| |]

expand derive [record, foo]
