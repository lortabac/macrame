-- The shapes and tags of Macrame.Shapes: a record description with an
-- optional field, and a macro that matches the tag.
module CoreShapes where

import Macrame
import Macrame.Shapes

user :: Macro RecordDesc
macro user = Record User [userName :: String, userAge :@ Optional :: Int]

optionals :: Macro (RecordDesc -> Expr)
macro optionals (Record _ fs) = expand names fs

names :: Macro ([Field] -> Expr)
macro names [] = []
macro names ((f :@ Optional :: _) : rest) = n : expand names rest
  where n = show f
macro names (_ : rest) = expand names rest

userOptionals :: [String]
userOptionals = expand optionals (expand user)
