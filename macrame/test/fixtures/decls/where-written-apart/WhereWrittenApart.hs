{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two equations written by hand in a where or a let, with a signature
-- or a pragma between them, stay apart: GHC reports them, as it does
-- without macros.
module WhereWrittenApart where

import Macrame

withSignature :: Macro (Var -> Decls)
macro withSignature v = [d|
    v :: Int -> Int
    v n = g n
      where
        g 0 = 1
        g :: Int -> Int
        g _ = 2
  |]

withPragma :: Macro (Var -> Decls)
macro withPragma v = [d|
    v :: Int -> Int
    v n = g n
      where
        g 0 = 1
        {-# INLINE g #-}
        g _ = 2
  |]

inLet :: Macro Expr
macro inLet =
  let f 0 = True
      f :: Int -> Bool
      f _ = False
   in f

expand withSignature foo

expand withPragma bar

k :: Int -> Bool
k = expand inLet
