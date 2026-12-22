{-# LANGUAGE TemplateHaskellQuotes #-}
-- A field type with a held use: descOf can't describe the type, so the
-- use that reads it gets a stand-in too.
module DescOfField where

import Macrame

e :: Macro (Ty -> Tyy)
macro e a = a

data T = T (expand e Int)

names :: Macro (DataDesc -> Decls)
macro names (DataDesc _ _) = [d|
    count :: Int
    count = 1
  |]

expand names (expand descOf T)
