module Main (main, answer, double, swap, allOf) where

import Control.Monad (unless)
import Macrame (Expr, Macro)
import System.Exit (exitFailure)

-- | Expands a few uses and checks their values.
main :: IO ()
main = do
  let ok =
        expand swap (1 :: Int, 'c') == ('c', 1)
          && expand allOf [True, 1 < (2 :: Int)]
          && expand double (expand answer) == (84 :: Int)
  unless ok exitFailure

-- | The answer.
answer :: Macro Expr

macro answer = 42

-- | Twice its argument.
double :: Macro (Expr -> Expr)

macro double x = x + x

-- | The two parts, the other way round.
swap :: Macro ((Expr, Expr) -> Expr)

macro swap (a, b) = (b, a)

-- | Whether every element holds.
allOf :: Macro ([Expr] -> Expr)

macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs
