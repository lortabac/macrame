{-# OPTIONS_GHC -Wno-unused-imports #-}

-- The imports are used only by macros, so GHC warns about them.
module Main (main, answer, double) where

import Control.Monad (unless)
import Examples.Lib
  ( allOf,
    constructorList,
    constructorNames,
    counter,
    named,
    pair,
    pub,
    shape,
    sumType,
  )
import Examples.Shapes (swap)
import Macrame (Expr, Macro, descOf)
import System.Exit (exitFailure)

-- | Expands a few uses and checks their values.
main :: IO ()
main = do
  let ok =
        expand swap (1 :: Int, 'c') == ('c', 1)
          && expand allOf [True, 1 < (2 :: Int)]
          && expand double (expand answer) == (84 :: Int)
          && expand pub 40 == (42 :: Int)
          && pingName Ping == "ping"
          && origin == (0, 0)
          && show (incClicks (Clicks 1)) == "Clicks 2"
          && colorNames == ["Red", "Green", "Blue"]
          && start == Red
          && sizeNames == ["Small", "Large"]
          && smallest == Small
          && show (Rect 1 2) == "Rect {width = 1.0, height = 2.0}"
          && (Circle 2).radius == 2
          && Empty /= Circle 0
  unless ok exitFailure

-- A type and a function, generated.
expand named Ping pingName "ping"

-- A counter type and its increment, with names built from 'clicks'.
expand counter clicks

-- | Some colors.
data Color = Red | Green | Blue deriving (Eq, Show)

-- | Where to start.
start :: Color
start = Red

-- The names of the colors, from the declaration.
expand constructorNames colorNames (expand descOf Color)

-- | Two sizes.
data Size = Small | Large deriving (Eq, Show)

-- | The smallest size.
smallest :: Size
smallest = Small

-- The names of the sizes, through a wrapper of another module.
expand constructorList Size

-- A sum type, from a description of another module.
expand sumType (expand shape)

-- | The origin of the plane.
origin :: expand pair Int
origin = (0, 0)

-- | The answer.
answer :: Macro Expr

macro answer = 42

-- | Twice its argument.
double :: Macro (Expr -> Expr)

macro double x = x + x
