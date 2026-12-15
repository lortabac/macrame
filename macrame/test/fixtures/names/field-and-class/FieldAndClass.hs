{-# LANGUAGE TemplateHaskellQuotes #-}

-- Placeholders at a record field label, a class name and a method,
-- built from an uppercase variable.
module FieldAndClass where

import Macrame

lens :: Macro (Con -> Decls)
macro lens T = [d|
    data T = T { fieldT :: Int }
    class HasT a where
      getT :: a -> Int
    instance HasT T where
      getT = fieldT
  |]
  where
    fieldT = uncapitalize T ++ "Field"
    HasT = "Has" ++ T
    getT = "get" ++ T

expand lens Box

total :: Int
total = getBox (Box 3) + boxField (Box 4)
