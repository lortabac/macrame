{-# LANGUAGE TemplateHaskellQuotes #-}

-- A use inside each kind of quotation is expanded there.
module Quotation where

import Language.Haskell.TH (DecsQ, ExpQ, PatQ, TypeQ)
import Language.Haskell.TH.Syntax (Code, Q)
import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

pair :: Macro (Ty -> Ty)
macro pair t = [t| (t, t) |]

gen :: Macro Decls
macro gen = [d| data Gen = Gen |]

e1 :: ExpQ
e1 = [| expand swap (1, 2) |]

e2 :: ExpQ
e2 = [e| expand swap ('a', 'b') |]

typed :: Code Q (Char, Char)
typed = [|| expand swap ('a', 'b') ||]

t :: TypeQ
t = [t| expand pair Int |]

p :: PatQ
p = [p| (x :: expand pair Int) |]

d :: DecsQ
d = [d| expand gen |]
