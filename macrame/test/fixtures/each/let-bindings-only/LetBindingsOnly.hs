{-# LANGUAGE TemplateHaskellQuotes #-}

-- A placeholder of a loop used only by other bindings can hold any
-- text: by a later let, or by another binding of the same let. Neither
-- is unused.
module LetBindingsOnly where

import Macrame

laterLet :: Macro ([Var] -> Decls)
macro laterLet vs = [d|
    each [ name :: Int | v <- vs, let word = "type", let name = v ++ capitalize word ]
    each name | v <- vs, let word = "type", let name = v ++ capitalize word = 1
  |]

sameLet :: Macro ([Var] -> Decls)
macro sameLet vs = [d|
    each [ name :: Int | v <- vs, let { word = "data"; name = v ++ capitalize word } ]
    each name | v <- vs, let { word = "data"; name = v ++ capitalize word } = 2
  |]

expand laterLet [one]

expand sameLet [two]
