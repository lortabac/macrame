{-# LANGUAGE TemplateHaskellQuotes #-}

-- A string placeholder at a pattern, and used by another binding.
module StringPlaceholder where

import Macrame

matcher :: Macro (Var -> Decls)
macro matcher f = [d|
    data Label = Label deriving Show
    matches :: String -> Bool
    matches key = True
    matches _ = False
  |]
  where
    key = show f
    Label = capitalize key

expand matcher name

yes :: Bool
yes = matches (show Name)
