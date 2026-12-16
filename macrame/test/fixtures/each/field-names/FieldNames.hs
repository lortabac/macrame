-- The names of the fields of a record, as strings, made by a
-- comprehension loop. Also a comprehension as an argument of a use and
-- inside a lambda.
module FieldNames where

import Macrame

data RecordDesc = Record Con [Field]

fieldNames :: Macro (RecordDesc -> Expr)
macro fieldNames (Record _ fields) =
  each [ name | (field :: _) <- fields, let name = show field ]

count :: Macro ([Expr] -> Expr)
macro count [] = 0 :: Int
macro count (_ : xs) = 1 + expand count xs

-- At [Expr], as an argument.
fieldCount :: Macro (RecordDesc -> Expr)
macro fieldCount (Record _ fields) = expand count (each [ field | (field :: _) <- fields ])

-- In code, inside a lambda.
labelled :: Macro (RecordDesc -> Expr)
macro labelled (Record _ fields) =
  \x -> (x :: Int, each [ name | (field :: _) <- fields, let name = show field ])

user :: Macro RecordDesc
macro user = Record User [userName :: String, userAge :: Int]

columns :: [String]
columns = expand fieldNames (expand user)

size :: Int
size = expand fieldCount (expand user)

tagged :: Int -> (Int, [String])
tagged = expand labelled (expand user)
