{-# LANGUAGE Arrows #-}
{-# LANGUAGE TemplateHaskell #-}

-- In splices of every kind, nothing captures the length of the clause,
-- though a local variable of the same use has that name. No errors.
module SameSpellingInSplice where

import Control.Arrow (returnA)
import Language.Haskell.TH (integerL, litE)
import Language.Haskell.TH.Syntax (unTypeCode, unsafeCodeCoerce)
import Macrame

-- The built name b is the local length, and the other length is not.
apart :: Macro (Var -> Expr)
macro apart v = (\v -> b + 1) (length [()])
  where b = "length"

-- The same with a polymorphic local.
polymorphic :: Macro (Var -> Expr)
macro polymorphic v = (let v a = a in b (b 1)) + length [()]
  where b = "length"

arrow :: Macro (Expr -> Expr)
macro arrow z = (proc length -> returnA -< length) z + length [()]

gen :: Macro (Var -> Var -> Decls)
macro gen f v = [d|
    pure (const [] (expand apart v))
    f :: Int
    f = $(litE (integerL (toInteger (expand apart v))))
  |]

pure (const [] (expand apart length, expand polymorphic length, expand arrow 1))

$(const (pure []) (expand apart length))

$(do _ <- [| expand apart length |]
     _ <- [d| n :: Int; n = expand apart length |]
     _ <- unTypeCode [|| expand apart length ||]
     pure [])

expand gen generated length

untyped, typed, quoted :: Int
untyped = $(litE (integerL (toInteger (expand apart length))))
typed = $$(unsafeCodeCoerce (litE (integerL (toInteger (expand arrow 1)))))
quoted = $([| expand apart length |])
