{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- A repeated equation or alternative has one right side: one macro per
-- case.
module Guarded where

import Macrame

equation :: Macro ([Con] -> Decls)
macro equation cs = [d|
    each f C
      | C <- cs = 1
      | otherwise = 2
  |]

alternative :: Macro ([Con] -> Expr)
macro alternative cs = \case
  Each C
    | C <- cs -> 1
    | otherwise -> 2
