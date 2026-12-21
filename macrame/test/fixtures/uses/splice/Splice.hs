{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

-- A use in the expression of a splice: in an expression (untyped and
-- typed), a pattern, a type and a top-level declaration.
module Splice where

import Data.Proxy (Proxy (..))
import Language.Haskell.TH (integerL, litE, litP, litT, numTyLit)
import Language.Haskell.TH.Syntax (liftTyped)
import Macrame

double :: Macro (Expr -> Expr)
macro double x = x * 2

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

n :: Integer
n = $(litE (integerL (expand double 21)))

m :: Int
m = $$(liftTyped (expand double 21 :: Int))

isAnswer :: Integer -> Bool
isAnswer $(litP (integerL (expand double 21))) = True
isAnswer _ = False

answer :: Proxy $(litT (numTyLit (expand double 21)))
answer = Proxy

-- Last, so that it splits nothing: fst of ([], ()) is [].
$(pure (fst (expand swap ((), []))))
