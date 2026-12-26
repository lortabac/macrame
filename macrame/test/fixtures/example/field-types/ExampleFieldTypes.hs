{-# LANGUAGE TemplateHaskellQuotes #-}

-- An expression macro builds a list of types with a type macro.
module ExampleFieldTypes where

import Macrame

data FieldMeta = Optional

fieldType :: Macro (Field -> Ty)
macro fieldType (_ :@ Optional :: t) = [t| Maybe t |]
macro fieldType (_ :: t)             = [t| t |]

fieldTypes :: Macro ([Field] -> [Ty])
macro fieldTypes fields = each [ expand fieldType f | f <- fields ]

-- A constructor with one positional field per field of the list.
positional :: Macro (Con -> [Field] -> Decls)
macro positional T fields = [d|
    data T = T (spread (expand fieldTypes fields))
      deriving (Show, Eq)
  |]

expand positional Point [x :: Int, y :@ Optional :: Int]

origin :: Point
origin = Point 0 Nothing
