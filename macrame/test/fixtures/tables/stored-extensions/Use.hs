{-# LANGUAGE Haskell2010 #-}

-- Without LambdaCase or TemplateHaskellQuotes, the clauses of Lib
-- still parse: with Lib's extensions. The import serves only macros:
-- marking it used is a later task.
module Use (l, t) where

import Lib (isLit, pairOf)

l :: String -> Bool
l = expand isLit "a"

t :: expand pairOf Int
t = (1, 2)
