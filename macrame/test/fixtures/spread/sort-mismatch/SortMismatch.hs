{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list of a spread with the wrong sort, at each element sort.
module SortMismatch where

import Macrame

exprs :: Macro (Expr -> Expr)
macro exprs x = [spread x]

listSort :: Macro ([Var] -> [Expr])
macro listSort vs = [spread vs]

types :: Macro ([Expr] -> Ty)
macro types es = [t| Either (spread es) |]

fields :: Macro ([Ty] -> Decls)
macro fields tys = [d|
    data T = T {spread :: tys}
  |]

constructors :: Macro ([Field] -> Decls)
macro constructors fs = [d|
    data T = Spread fs
  |]

inCode :: Macro ([Ty] -> Expr)
macro inCode tys = \x -> [x, spread tys]
