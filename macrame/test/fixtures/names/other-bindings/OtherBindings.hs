{-# LANGUAGE TemplateHaskellQuotes #-}

-- Bindings written out of order; a placeholder used only in another
-- binding, holding a reserved word; a built 'each'.
module OtherBindings where

import Macrame

other :: Macro (Var -> Decls)
macro other field = [d|
    data Kind = Kind deriving Show
    bare :: String
    bare = label
    loop :: Int
    loop = 1
  |]
  where
    label = show bare
    bare = uncapitalize (dropPrefix prefix field)
    prefix = "user"
    kw = "type"
    Kind = capitalize kw ++ capitalize field
    loop = "each"

expand other userName

k :: TypeUserName
k = TypeUserName

total :: Int
total = each + length name
