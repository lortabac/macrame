{-# LANGUAGE TemplateHaskellQuotes #-}
-- At the top of a declaration body nothing is a local binder:
-- definitions, methods, fields and constructors keep their names. The
-- parameters of the functions and methods are local binders.
module DeclarationBody where

import Macrame

decls :: Macro (Con -> Decls)
macro decls T = [d|
    data T = T { field :: Int }

    instance Show T where
      show t = "T " ++ show (field t)

    top :: T -> Int
    top x = field x + helper

    helper :: Int
    helper = 1
  |]

expand decls Thing

x :: Int
x = top (Thing 2)
