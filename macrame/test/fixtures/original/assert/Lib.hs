-- The example of names resolved where they are written: ==, pure,
-- show and the unexported assertEqFailed are Lib's.
module Lib (assertEq) where

import Macrame (Expr, Macro)

assertEq :: Macro (Expr -> Expr -> Expr)
macro assertEq a b =
  if a == b then pure () else assertEqFailed (show a) (show b)

assertEqFailed :: String -> String -> IO ()
assertEqFailed x y = putStrLn (x ++ " /= " ++ y)
