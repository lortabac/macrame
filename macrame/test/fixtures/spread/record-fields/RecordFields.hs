{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spreads of record fields.
module RecordFields where

import Macrame

record :: Macro (Con -> [Field] -> Decls)
macro record T fields = [d|
    data T = T { ident :: Int, spread :: fields }
  |]

prefixed :: Macro ([Field] -> [Field])
macro prefixed fs = fs

computed :: Macro (Con -> [Field] -> Decls)
macro computed T fields = [d|
    data T = T { spread :: expand prefixed fields }
  |]

gadt :: Macro (Con -> [Field] -> Decls)
macro gadt T fields = [d|
    data T where
      T :: { spread :: fields } -> T
  |]

wrapped :: Macro (Con -> [Field] -> Decls)
macro wrapped T fields = [d|
    newtype T = T { spread :: fields }
  |]

expand record A [name :: String, age :: Int]

expand computed B [size :: Double]

expand computed E []

expand gadt G [gx :: Int, gy :: Bool]

expand wrapped N [unN :: Int]
