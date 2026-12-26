{-# LANGUAGE TemplateHaskellQuotes #-}

-- A shape that describes several kinds of type: one clause per
-- constructor.
module ExampleTypeDesc where

import Macrame

data TypeDesc
  = Record Con [Field]
  | Sum Con [Constr]

declare :: Macro (TypeDesc -> Decls)
macro declare (Record T fields) = [d|
    data T = T { spread :: fields }
  |]
macro declare (Sum T cons) = [d|
    data T = Spread cons
  |]

expand declare (Record User [userName :: String])
expand declare (Sum Color [PosCon Red [], PosCon Green []])

ada :: User
ada = User {userName = "Ada"}

red :: Color
red = Red
