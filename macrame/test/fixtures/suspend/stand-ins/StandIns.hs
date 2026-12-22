{-# LANGUAGE TemplateHaskellQuotes #-}
-- Uses that involve a suspended macro are replaced by stand-ins: a
-- private value in an expression, a private type in a type, nothing for
-- a line. GHC reports the bad names and the references to what a
-- dropped line would define, and nothing else. The sound use still
-- expands.
module StandIns where

import Macrame

data Meta = Opt Feild                 -- a shape with a misspelled field type

e :: Macro (Expr -> Exprr)            -- a misspelled sort
macro e x = x

t :: Macro (Tyy -> Ty)
macro t a = a

d :: Macro (Con -> Declss)
macro d T = [d| data T = T |]

tagged :: Macro (Expr -> Expr)        -- its clause uses the shape
macro tagged (x :@ Opt) = x

viaE :: Macro (Expr -> Expr)          -- expands a suspended macro
macro viaE x = expand e x

viaD :: Macro (Con -> Decls)
macro viaD T = [d| expand d T |]

swap :: Macro ((Expr, Expr) -> Expr)  -- sound
macro swap (a, b) = (b, a)

x1 = expand e 1
x2 y = expand viaE (y :@ Opt)
x3 = expand tagged 2
x4 = expand swap (expand e 1, 2)      -- a nested use: the whole use is held
x5 :: expand t Int -> Int
x5 _ = 1
data D = D (expand t (Int :@ Opt))
expand d Gen
expand viaD Gen2
r1 = Gen                              -- what the line would define
r2 :: Gen2 -> Int
r2 _ = 1
ok :: (Int, Int)
ok = expand swap (1, 2)
