{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE ViewPatterns #-}
-- For MixedHere.
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- | Macros that define pattern synonyms. The variables bound in them are
-- spelled like a name of this module or like one of the Prelude, and
-- mean neither.
module Examples.Synonyms
  ( Box (..),
    parameter,
    importedParameter,
    lambda,
    importedLambda,
    group,
    viewed,
    mixed,
    pattern MixedHere,
  )
where

import Macrame (Con, Decls, Macro)

-- | A number in a box.
newtype Box = Box Int deriving (Eq, Show)

-- | Not exported.
x :: Int
x = 99

-- | The parameter of the synonym and that of its equation.
parameter :: Macro (Con -> Decls)

macro parameter P =
  [d|
    pattern P :: Int -> Box
    pattern P x <- Box x where P x = Box x
    |]

-- | The same, with a name of the Prelude.
importedParameter :: Macro (Con -> Decls)

macro importedParameter P =
  [d|
    pattern P :: Int -> Box
    pattern P maxBound <- Box maxBound where P maxBound = Box maxBound
    |]

-- | A lambda.
lambda :: Macro (Con -> Decls)

macro lambda P =
  [d|
    pattern P :: Int -> Box
    pattern P z <- Box z where P z = Box ((\x -> x) z)
    |]

-- | The same, with a name of the Prelude.
importedLambda :: Macro (Con -> Decls)

macro importedLambda P =
  [d|
    pattern P :: Int -> Box
    pattern P z <- Box z where P z = Box ((\maxBound -> maxBound) z)
    |]

-- | A let.
group :: Macro (Con -> Decls)

macro group P =
  [d|
    pattern P :: Int -> Box
    pattern P z <- Box z where P z = Box (let x = z; maxBound = x in maxBound)
    |]

-- | A view pattern: it matches a number one lower.
viewed :: Macro (Con -> Decls)

macro viewed P =
  [d|
    pattern P :: Int -> Box
    pattern P z <- Box ((\x -> x + 1) -> z)
    |]

-- | The last x is the one of this module.
mixed :: Macro (Con -> Decls)

macro mixed P =
  [d|
    pattern P :: Int -> Box
    pattern P x <- Box x where P z = Box ((\x -> x) z + x)
    |]

-- Used here too: the last x is not the local one.
expand mixed MixedHere
