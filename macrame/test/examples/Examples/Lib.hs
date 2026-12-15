{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Macros that other modules use: swap and allOf, pub, whose body
-- expands a macro this module does not export, and named, a
-- declaration macro.
module Examples.Lib (swap, allOf, pub, named) where

import Macrame (Con, Decls, Expr, Macro, Str, Var)

-- | The two parts, the other way round.
swap :: Macro ((Expr, Expr) -> Expr)

macro swap (a, b) = (b, a)

-- | Whether every element holds.
allOf :: Macro ([Expr] -> Expr)

macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

-- | One more.
helper :: Macro (Expr -> Expr)

macro helper x = x + 1

-- | Two more.
pub :: Macro (Expr -> Expr)

macro pub x = expand helper (expand helper x)

-- | A type with one constructor, and a function that gives its name.
named :: Macro (Con -> Var -> Str -> Decls)

macro named T f s =
  [d|
    data T = T deriving (Eq, Show)

    f :: T -> String
    f T = s
    |]
