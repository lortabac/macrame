{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Three consumers of the description of a type with positional fields:
-- render shows a value, equal compares two, bump adds one to every Int.
-- Four of their helpers don't cover every argument, so each of those gets
-- a warning.
module Examples.Positional.Consumers (render, equal, bump) where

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

equal :: Macro (DataDesc -> Decls)
macro equal (DataDesc T cons) = [d|
    equalT :: T -> T -> Bool
    expand equalEqs equalT cons
    expand otherwiseFalse equalT cons
  |]
  where equalT = "equal" ++ T

equalEqs :: Macro (Var -> [Constr] -> Decls)
macro equalEqs _ [] = [d| |]
macro equalEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) (C (Spread ys)) =
      expand allEqual [spread xs] [spread ys]
    expand equalEqs f cs
  |]
  where
    xs = freshLocals tys
    ys = freshLocals tys

allEqual :: Macro ([Expr] -> [Expr] -> Expr)
macro allEqual [] []             = True
macro allEqual (x : xs) (y : ys) = x == y && expand allEqual xs ys

otherwiseFalse :: Macro (Var -> [Constr] -> Decls)
macro otherwiseFalse _ []  = [d| |]
macro otherwiseFalse _ [_] = [d| |]
macro otherwiseFalse f _   = [d| f _ _ = False |]

bump :: Macro (DataDesc -> Decls)
macro bump (DataDesc T cons) = [d|
    bumpT :: T -> T
    expand bumpEqs bumpT cons
  |]
  where bumpT = "bump" ++ T

bumpEqs :: Macro (Var -> [Constr] -> Decls)
macro bumpEqs _ [] = [d| |]
macro bumpEqs f (PosCon C tys : cs) = [d|
    f (C (Spread xs)) = C (spread (expand bumpAll tys [spread xs]))
    expand bumpEqs f cs
  |]
  where xs = freshLocals tys

bumpAll :: Macro ([Ty] -> [Expr] -> [Expr])
macro bumpAll [] []                = []
macro bumpAll (Int : ts) (x : xs) = (x + 1) : expand bumpAll ts xs
macro bumpAll (_ : ts)   (x : xs) = x : expand bumpAll ts xs
