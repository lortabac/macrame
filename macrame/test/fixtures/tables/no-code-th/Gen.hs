{-# LANGUAGE TemplateHaskellQuotes #-}

-- Use, which has TemplateHaskell, imports this module: it gets code
-- even under -fno-code, and keeps its table as usual. So would a module
-- imported through another one, or by a module with QuasiQuotes.
module Gen (gen, genPub) where

import Language.Haskell.TH (Exp, Q)
import Macrame (Expr, Macro)

gen :: Q Exp
gen = [|7 :: Int|]

genHelper :: Macro (Expr -> Expr)
macro genHelper x = x * 2

genPub :: Macro (Expr -> Expr)
macro genPub x = expand genHelper x
