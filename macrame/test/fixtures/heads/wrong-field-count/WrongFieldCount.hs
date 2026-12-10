-- Tags with the wrong number of fields.
module WrongFieldCount where

import Macrame (Con, Expr, Field, Macro, Str)

data RecordDesc = Record Con [Field]

data Meta = Key Str | Optional

m1 :: Macro (RecordDesc -> Expr)
macro m1 (Record T) = 1

m2 :: Macro (Expr -> Expr)
macro m2 (x :@ Key) = 1

m3 :: Macro (Expr -> Expr)
macro m3 (x :@ Optional 1) = 1
