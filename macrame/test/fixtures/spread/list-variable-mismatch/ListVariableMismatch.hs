{-# LANGUAGE TemplateHaskellQuotes #-}

-- The list of a spread with the wrong sort, in a list at a sort
-- variable. The first term that fixes the variable wins.
module ListVariableMismatch where

import Macrame

count :: Macro ([a] -> Expr)
macro count [] = 0
macro count (_ : xs) = 1 + expand count xs

namesFirst :: Macro ([Var] -> [Expr] -> Expr)
macro namesFirst vars es = expand count [spread vars, spread es]

nameFirst :: Macro (Var -> Expr -> Expr)
macro nameFirst v e = expand count [v, e]

typesInExprs :: Macro ([Expr] -> [Ty] -> Expr)
macro typesInExprs es tys = expand count [spread es, spread tys]

exprsInTypes :: Macro ([Ty] -> [Expr] -> Expr)
macro exprsInTypes tys es = expand count [spread tys, spread es]

wrongHead :: Macro ([Expr] -> [Var] -> Expr)
macro wrongHead es vars = expand count [spread es, spread (1 : vars)]

-- The tail is reported, not the head, as in a list at [Expr].
wrongTail :: Macro ([Expr] -> [Ty] -> Expr)
macro wrongTail es tys = expand count [spread es, spread (1 : tys)]

localBinder :: Macro ([Expr] -> Expr)
macro localBinder es = \o -> expand count [spread es, spread o]

literal :: Macro ([Expr] -> Expr)
macro literal es = expand count [spread es, spread 1]

-- Nothing fixes the variable.
notAList :: Macro (Expr -> Expr)
macro notAList x = expand count [spread x]
