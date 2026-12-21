{-# LANGUAGE TemplateHaskellQuotes #-}

-- A type a quoted line generates is not the module's: plain UnknownType.
module GeneratedInQuotation where

import Language.Haskell.TH (DecsQ)
import Macrame

outline :: Macro (DataDesc -> Expr)
macro outline (DataDesc _ _) = ()

gen :: Macro Decls
macro gen = [d| data Gen = Gen |]

quoted :: DecsQ
quoted = [d| expand gen |]

gens :: ()
gens = expand outline (expand descOf Gen)
