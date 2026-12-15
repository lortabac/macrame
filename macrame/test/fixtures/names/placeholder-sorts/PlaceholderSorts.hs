{-# LANGUAGE TemplateHaskellQuotes #-}

-- Placeholders where their sort doesn't fit.
module PlaceholderSorts where

import Macrame

p1 :: Macro (Var -> Expr)
macro p1 x = expand getField x
  where getField = "get" ++ capitalize x

applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x f = expand f x

p2 :: Macro (Var -> Expr)
macro p2 x = expand applyTo 1 g
  where g = "g" ++ x

p3 :: Macro (Var -> Decls)
macro p3 x = [d| s = 1 |]
  where s = show x

p4 :: Macro (Var -> Ty)
macro p4 x = [t| Maybe s |]
  where s = show x
