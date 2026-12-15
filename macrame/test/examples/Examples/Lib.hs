{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Macros that other modules use:
--
-- * swap, allOf;
-- * pub, whose body expands a macro this module does not export;
-- * named, a declaration macro;
-- * counter, a declaration macro with built names;
-- * pair, a type macro.
module Examples.Lib (swap, allOf, pub, named, counter, pair) where

import Macrame (Con, Decls, Expr, Macro, Str, Ty, Var)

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

-- | A counter type, named after the argument, and a function that adds
-- one to it.
counter :: Macro (Var -> Decls)

macro counter name =
  [d|
    newtype Name = Name Int deriving (Show)

    incName :: Name -> Name
    incName (Name n) = Name (n + 1)
    |]
  where
    Name = capitalize name
    incName = "inc" ++ capitalize name

-- | Two values of one type.
pair :: Macro (Ty -> Ty)

macro pair t = [t|(t, t)|]
