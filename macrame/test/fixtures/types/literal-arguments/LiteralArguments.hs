{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Literals as arguments of type macros. At Str and Expr they are
-- tests; at Ty they are written back as type literals.
module LiteralArguments where

import Data.Proxy (Proxy)
import Macrame

pick :: Macro (Str -> Ty)

macro pick "text" = [t| Int |]
macro pick _ = [t| Bool |]

num :: Macro (Expr -> Ty)

macro num 3 = [t| Int |]
macro num 'c' = [t| Char |]
macro num _ = [t| Bool |]

idT :: Macro (Ty -> Ty)

macro idT t = [t| t |]

p1 :: expand pick "text"
p1 = 0

p2 :: expand num 3
p2 = 0

p3 :: expand num 'c'
p3 = 'x'

s :: Proxy (expand idT "text")
s = undefined

n :: Proxy (expand idT 3)
n = undefined

ch :: Proxy (expand idT 'c')
ch = undefined
