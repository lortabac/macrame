module Main (main, answer, double) where

import Macrame (Expr, Macro)

-- | Nothing to run: this suite passes if it compiles with -fplugin=Macrame.
main :: IO ()
main = pure ()

-- | The answer.
answer :: Macro Expr

macro answer = 42

-- | Twice its argument.
double :: Macro (Expr -> Expr)

macro double x = x + x
