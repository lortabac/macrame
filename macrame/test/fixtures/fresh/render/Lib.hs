{-# LANGUAGE TemplateHaskellQuotes #-}

module Lib where

import Macrame

render :: Macro (DataDesc -> Decls)
macro render (DataDesc T cons) = [d|
    renderT :: T -> String
    expand renderEqs renderT cons
  |]
  where renderT = "render" ++ T

renderEqs :: Macro (Var -> [Constr] -> Decls)
macro renderEqs _ [] = [d| |]
macro renderEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = unwords (label : each [ show x | x <- xs ])
    expand renderEqs f cs
  |]
  where
    label = show C
    xs    = freshLocals tys
macro renderEqs f (RecCon C fields : cs) = [d|
    f v@C{} = unwords (label : each [ show (field v) | (field :: _) <- fields ])
    expand renderEqs f cs
  |]
  where label = show C
