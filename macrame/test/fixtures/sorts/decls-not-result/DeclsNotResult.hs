module DeclsNotResult where

import Macrame (Decls, Expr, Macro)

data Desc = Desc Decls

type D = Decls

parameter :: Macro (Decls -> Expr)
macro parameter _x = 1

list :: Macro ([Decls] -> Expr)
macro list _x = 1

tuple :: Macro ((Expr, Decls) -> Expr)
macro tuple _x = 1

field :: Macro (Desc -> Expr)
macro field _x = 1

synonym :: Macro (D -> Expr)
macro synonym _x = 1
