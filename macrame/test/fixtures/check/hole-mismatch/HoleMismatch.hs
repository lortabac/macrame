{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Head variables in code, at places that don't take their sort.
module HoleMismatch where

import Macrame

data R = R {e :: Int}

f :: Macro (Expr -> Expr)
macro f x = x

counter :: Macro (Var -> Decls)
macro counter _name = [d| |]

m :: Macro ([Expr] -> Expr)
macro m xs = f xs

m2 :: Macro ([Expr] -> Expr)
macro m2 xs = 1 : xs

tyVar :: Macro (Ty -> Expr)
macro tyVar t = Just t

exprInType :: Macro (Expr -> Ty)
macro exprInType e = [t| Maybe e |]

binder :: Macro (Expr -> Decls)
macro binder e = [d| e = 1 |]

patVar :: Macro (Expr -> Expr)
macro patVar e = \e -> 1

backtick :: Macro (Expr -> Expr)
macro backtick e = 1 `e` 2

conBinder :: Macro (Con -> Decls)
macro conBinder c = [d| c = 1 |]

asPat :: Macro (Str -> Expr)
macro asPat s = \s@(Just _) -> 1

pun :: Macro (Expr -> Expr)
macro pun e = R {e}

n :: Macro Expr
macro n = f (expand counter foo)
