{-# LANGUAGE TemplateHaskellQuotes #-}

-- Leave some elements out with a recursive macro: a loop never skips.
module ExampleVisible where

import Macrame

data Visibility = Hidden

visible :: Macro ([Field] -> [Field])
macro visible []                        = []
macro visible ((_ :@ Hidden :: _) : fs) = expand visible fs
macro visible (f : fs)                  = f : expand visible fs

record :: Macro (Con -> [Field] -> Decls)
macro record T fields = [d|
    data T = T { spread :: expand visible fields }
  |]

expand record User [userName :: String, userToken :@ Hidden :: String, userAge :: Int]

ada :: User
ada = User {userName = "Ada", userAge = 36}
