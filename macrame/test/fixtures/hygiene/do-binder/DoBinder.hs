-- Binders of a do block scope over the statements after them.
module DoBinder where

import Macrame

twiceIO :: Macro (Expr -> Expr)
macro twiceIO act = do
  r <- act
  r' <- act
  let both = r ++ r'
  pure both

run :: [Int] -> IO [Int]
run r = expand twiceIO (pure r)
