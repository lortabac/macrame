{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Bodies with each or Each are not checked yet. The spread of l1 is,
-- and it is fine. One unrelated error shows that the rest is.
module ReservedLoopWords where

import Macrame

l1 :: Macro ([Expr] -> [Expr])
macro l1 xs = [spread xs]

l2 :: Macro ([Expr] -> [Expr])
macro l2 xs = each [x | x <- xs]

l3 :: Macro ([Con] -> Expr)
macro l3 cons = \case Each C | C <- cons -> 1

l4 :: Macro ([Var] -> Decls)
macro l4 fs = [d| each [ f :: Int | f <- fs ] |]

bad :: Macro Expr
macro bad = expand nope
