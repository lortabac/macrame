{-# LANGUAGE TemplateHaskellQuotes #-}

-- A data constructor in a pattern and a class in a constraint: from
-- the Prelude, and Lib's own.
module Lib (fromJust', shown, Shape, size) where

import Macrame (Decls, Expr, Macro, Var)

data Shape = Square Int | Dot

class Measured a where
  measure :: a -> Int

instance Measured Shape where
  measure (Square n) = n
  measure Dot = 0

fromJust' :: Macro (Expr -> Expr)
macro fromJust' x = case x of
  Just y -> y
  Nothing -> 0

shown :: Macro (Var -> Decls)
macro shown f = [d|
    f :: (Show a) => a -> String
    f = show
  |]

size :: Macro (Var -> Decls)
macro size f = [d|
    f :: (Measured a) => a -> Int
    f v = case Square (measure v) of
      Square n -> n
  |]
