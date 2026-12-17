{-# LANGUAGE TemplateHaskellQuotes #-}
-- descOf is only used by macros, so GHC warns about the import.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- | Macros that other modules use:
--
-- * swap, allOf;
-- * pub, whose body expands a macro this module does not export;
-- * named, a declaration macro;
-- * counter, a declaration macro with built names;
-- * pair, a type macro;
-- * constructorNames, a declaration macro that takes a description;
-- * constructorList, a wrapper that names descOf on its argument;
-- * shape and sumType, a sum type from a description;
-- * enum, an enumeration with a function that names each constructor,
--   with loops;
-- * distinctCount, whose body uses names this module does not export.
module Examples.Lib
  ( swap,
    allOf,
    pub,
    named,
    counter,
    pair,
    constructorNames,
    constructorList,
    SumDesc (..),
    shape,
    sumType,
    enum,
    distinctCount,
  )
where

import Data.Map qualified as Map
import Macrame (Con, Constr (..), DataDesc (..), Decls, Expr, Macro, Str, Ty, Var, descOf)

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

-- | A list of the constructor names of a type, as strings, named by
-- the first argument. Use it with @expand descOf T@.
constructorNames :: Macro (Var -> DataDesc -> Decls)

macro constructorNames f (DataDesc _ cs) =
  [d|
    f :: [String]
    f = expand conNames cs
    |]

-- | The constructor names of a type declared where it is used, as a list
-- named after the type: @expand constructorList Size@ defines @sizeNames@.
constructorList :: Macro (Con -> Decls)

macro constructorList T = [d|expand constructorNames n (expand descOf T)|]
  where
    n = uncapitalize T ++ "Names"

-- | The names of some constructors, as strings.
conNames :: Macro ([Constr] -> Expr)

macro conNames [] = []
macro conNames (PosCon c _ : rest) = n : expand conNames rest
  where
    n = show c
macro conNames (RecCon c _ : rest) = n : expand conNames rest
  where
    n = show c

-- | A sum type: its name and its constructors.
data SumDesc = Sum Con [Constr]

-- | Some shapes: two with record fields, one with no field.
shape :: Macro SumDesc

macro shape =
  Sum
    Shape
    [ RecCon Circle [radius :: Double],
      RecCon Rect [width :: Double, height :: Double],
      PosCon Empty []
    ]

-- | The sum type of a description, with 'Eq' and 'Show'.
sumType :: Macro (SumDesc -> Decls)

macro sumType (Sum T cons) =
  [d|
    data T = Spread cons deriving (Eq, Show)
    |]

-- | An enumeration of the constructors given, and @describe@, which
-- gives the name of each one.
enum :: Macro (Con -> [Con] -> Decls)

macro enum T cons =
  [d|
    data T = Spread (expand nullary cons)
      deriving (Show, Eq, Enum, Bounded)

    describe :: T -> String

    each describe C
      | C <- cons,
        let label = show C =
          label
    |]

-- | A constructor with no field for each name.
nullary :: Macro ([Con] -> [Constr])

macro nullary cons = each [PosCon C [] | C <- cons]

-- | How many distinct elements a list has. The body uses a helper, a
-- record and its field, and Map, which only this module has: they mean
-- the same at every use.
distinctCount :: Macro (Expr -> Expr)

macro distinctCount xs =
  case Tally {count = Map.size (Map.fromList (pairs xs))} of
    Tally {count = n} -> n

-- | Not exported: only a body uses it.
newtype Tally = Tally {count :: Int}

-- | Not exported: only a body uses it.
pairs :: [a] -> [(a, ())]
pairs = map (\x -> (x, ()))
