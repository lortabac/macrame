-- The numbers a fresh list takes. Nothing reads the lists here: look at
-- the b of inner, its number comes after those of the list.
module Numbers where

import Macrame

inner :: Macro (Expr -> Expr)
macro inner e = \b -> (e, b)

outer :: Macro ([Ty] -> Expr)
macro outer tys = \a -> expand inner a
  where _xs = freshLocals tys

two :: Int -> Bool -> (Int, Bool)
two = expand outer [Int, Bool]

none :: Int -> Bool -> (Int, Bool)
none = expand outer []

-- The body is renamed once, the let is built once per element.
perElement :: Macro ([[Ty]] -> Expr)
macro perElement tyss =
  each [ \a -> expand inner a | tys <- tyss, let _xs = freshLocals tys ]

copies :: [Int -> Bool -> (Int, Bool)]
copies = expand perElement [[Int], [Bool, Char]]

-- Each loop has its own list, of the same name.
sideBySide :: Macro ([[Ty]] -> [[Expr]] -> Expr)
macro sideBySide tyss ess =
  ( each [ \a -> expand inner a | tys <- tyss, let _xs = freshLocals tys ],
    each [ \a -> expand inner a | es <- ess, let _xs = freshLocals es ]
  )

both :: ([Int -> Bool -> (Int, Bool)], [Char -> () -> (Char, ())])
both = expand sideBySide [[Int, Bool]] [['c'], []]

parentheses :: Macro ([Ty] -> Expr)
macro parentheses tys = \a -> expand inner a
  where _xs = freshLocals (tys)

inParentheses :: Int -> Bool -> (Int, Bool)
inParentheses = expand parentheses [Int, Bool]

-- A list at a sort variable.
poly :: Macro ([a] -> Expr)
macro poly as = \a -> expand inner a
  where _xs = freshLocals as

viaExprs :: Macro ([Expr] -> Expr)
macro viaExprs es = expand poly es

atVariable :: Int -> Bool -> (Int, Bool)
atVariable = expand viaExprs [1, 2, 3]
