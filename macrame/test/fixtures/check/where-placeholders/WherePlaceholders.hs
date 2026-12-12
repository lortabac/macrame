-- Clauses with a 'where' part are skipped: no message for them. One
-- unrelated error shows that the rest is checked.
module WherePlaceholders where

import Macrame

greet :: Macro (Str -> Expr)
macro greet _s = 1

jsonKey :: Macro (Con -> Var -> Str)
macro jsonKey ty field = key
  where key = show (uncapitalize (dropPrefix (uncapitalize ty) field))

hello :: Macro (Var -> Expr)
macro hello field = expand greet label
  where
    label = show field

bad :: Macro Expr
macro bad = expand nope
