{-# LANGUAGE TemplateHaskell #-}
-- A stand-in in a splice of segment 1; a macro of segment 2 is
-- suspended by a type a line generates. Only Exprr is reported.
module SpliceLaterSegment where

import Language.Haskell.TH
import Macrame

e :: Macro (Expr -> Exprr)
macro e x = x

class C a where c :: a -> Integer
instance C Int where c _ = $(litE (integerL (expand e 2)))

pure []

mkGen :: Macro (Con -> Decls)
macro mkGen T = [d| data T = T |]

expand mkGen Gen

m :: Macro (Gen -> Expr)
macro m _ = 1

w :: Integer
w = expand m Gen
