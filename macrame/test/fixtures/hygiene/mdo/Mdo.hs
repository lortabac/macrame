{-# LANGUAGE RecursiveDo #-}

-- In mdo every binder but the last statement's scopes over the whole
-- block; in rec, over the whole rec block and what follows.
module Mdo where

import Macrame

knot :: Macro (Expr -> Expr)
macro knot x = mdo
  let ys = x : take 2 zs
  zs <- pure ys
  pure zs

recBlock :: Macro (Expr -> Expr)
macro recBlock x = do
  rec a <- pure (x : take 1 b)
      b <- pure a
  pure b

one :: Int -> IO [Int]
one zs = expand knot zs

two :: Int -> IO [Int]
two b = expand recBlock b
