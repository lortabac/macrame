{-# LANGUAGE TemplateHaskellQuotes #-}

-- A comprehension can't be written in a type: GHC's parser rejects it.
module InType where

import Macrame

listType :: Macro ([Ty] -> Ty)
macro listType ts = [t| (each [ t | t <- ts ]) |]
