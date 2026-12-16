{-# LANGUAGE TemplateHaskellQuotes #-}

-- each must stand in front of a comprehension or a prefix equation
-- whose first pattern is a lowercase variable: one macro per case.
module NotInFront where

import Macrame

onVariable :: Macro ([Expr] -> Expr)
macro onVariable xs = each xs

onList :: Macro Expr
macro onList = each [1, 2]

onApplication :: Macro ([Expr] -> Expr)
macro onApplication xs = each (reverse xs)

inCode :: Macro ([Expr] -> Expr)
macro inCode xs = \y -> each xs y

noPattern :: Macro Decls
macro noPattern = [d|
    each = 1
  |]

noPatternGuarded :: Macro ([Con] -> Decls)
macro noPatternGuarded cs = [d|
    each | C <- cs = 1
  |]

wildcardFirst :: Macro ([Con] -> Decls)
macro wildcardFirst cs = [d|
    each _ x | C <- cs = x
  |]

constructorFirst :: Macro ([Con] -> Decls)
macro constructorFirst cs = [d|
    each (Just y) x | C <- cs = x
  |]

infixEquation :: Macro ([Con] -> Decls)
macro infixEquation cs = [d|
    x `each` y | C <- cs = x
  |]
