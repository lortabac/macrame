{-# LANGUAGE TemplateHaskellQuotes #-}

-- Reads of a list that no Spread binds.
module ScopeUnbound where

import Macrame

data P = P Int Int

noSpread :: Macro ([Ty] -> Expr)
macro noSpread tys = each [ show x | x <- xs ]
  where xs = freshLocals tys

threeReads :: Macro ([Ty] -> Expr)
macro threeReads tys = \y ->
  (each [ show x | x <- xs ], y, each [ show x | x <- xs ], each [ show x | x <- xs ])
  where xs = freshLocals tys

wholeBody :: Macro ([Ty] -> [Expr])
macro wholeBody tys = each [ x | x <- xs ]
  where xs = freshLocals tys

loopLetList :: Macro ([[Ty]] -> Expr)
macro loopLetList tyss = each [ each [ show x | x <- xs ] | tys <- tyss, let xs = freshLocals tys ]

signatureLoop :: Macro ([Ty] -> Decls)
macro signatureLoop tys = [d|
    each [ g :: Int | _ <- xs, let g = "g" ++ "h" ]
  |]
  where xs = freshLocals tys

-- Two lists of one spelling: the Spread is of the first.
twoLoops :: Macro ([[Ty]] -> Expr)
macro twoLoops tyss = \_ ->
  ( each [ \(P (Spread xs)) -> each [ show x | x <- xs ] | tys <- tyss, let xs = freshLocals tys ],
    each [ each [ show x | x <- xs ] | tys <- tyss, let xs = freshLocals tys ]
  )

-- The error is at the leftmost read, in the right side.
whereIsLeft :: Macro (Var -> [Ty] -> Decls)
macro whereIsLeft f tys = [d|
    f = each [ show x | x <- xs ]
      where r = each [ show x | x <- xs ]
  |]
  where xs = freshLocals tys
