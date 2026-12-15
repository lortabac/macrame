{-# LANGUAGE TemplateHaskellQuotes #-}

-- A counter type and its increment, with names built from the argument.
module Counter where

import Macrame

counter :: Macro (Var -> Decls)
macro counter name = [d|
    newtype Name = Name Int deriving Show
    incName :: Name -> Name
    incName (Name n) = Name (n + 1)
  |]
  where
    Name    = capitalize name
    incName = "inc" ++ capitalize name

expand counter clicks

start :: Clicks
start = incClicks (Clicks 0)
