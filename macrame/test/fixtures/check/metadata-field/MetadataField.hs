-- A field of metadata of the wrong sort.
module MetadataField where

import Macrame

data Meta = Key Str

f :: Macro (Expr -> Expr)
macro f x = x

y = expand f (x :@ Key 1)
