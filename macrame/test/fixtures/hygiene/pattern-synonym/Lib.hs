{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- The variables bound in a pattern synonym declaration keep their names,
-- so they capture the same name in an argument. The binders inside an
-- expand written there are renamed.
module Lib (C (..), synonym, inLambda, inLet, inExpand) where

import Macrame

data C = C Int

synonym :: Macro (Con -> Expr -> Expr -> Decls)
macro synonym P f e = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P x = f x e
  |]

inLambda :: Macro (Con -> Expr -> Decls)
macro inLambda P e = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P x = C ((\y -> y + e) x)
  |]

inLet :: Macro (Con -> Expr -> Decls)
macro inLet P e = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P x = C (let y = x in y + e)
  |]

plus :: Macro (Expr -> Expr -> Expr)
macro plus a e = (\y -> y + e) a

inExpand :: Macro (Con -> Expr -> Decls)
macro inExpand P e = [d|
    pattern P :: Int -> C
    pattern P x <- C x where P x = C (expand plus x e)
  |]
