-- A clause that asks for a tag comes first; the next one takes the
-- rest.
module ExampleParser where

import Macrame

data FieldMeta
  = Optional
  | Key Str
  | Default Expr

parser :: Macro (Field -> Expr)
macro parser (f :@ Optional :: _) = optionalField f
macro parser (f :: _)             = requiredField f

optionalField :: String -> String
optionalField f = f ++ "?"

requiredField :: String -> String
requiredField f = f

userName, userAge :: String
userName = "name"
userAge = "age"

parsers :: [String]
parsers =
  [ expand parser (userName :: Text),
    expand parser (userAge :@ Optional :: Int),
    expand parser (userAge :@ Key "age" :@ Default (-1) :: Int)
  ]
