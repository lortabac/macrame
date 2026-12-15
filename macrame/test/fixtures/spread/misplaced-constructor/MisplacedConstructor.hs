{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Spread where only a constructor of a data declaration can be: one
-- macro per case.
module MisplacedConstructor where

import Macrame

bare :: Macro (Expr -> Expr)
macro bare x = Spread x

argument :: Macro (Expr -> Expr)
macro argument x = id (Spread x)

element :: Macro (Expr -> Expr)
macro element x = [Spread x]

parenthesised :: Macro (Expr -> Expr)
macro parenthesised x = (Spread x)

inType :: Macro (Ty -> Ty)
macro inType t = [t| Maybe (Spread t) |]

lambdaPattern :: Macro (Expr -> Expr)
macro lambdaPattern x = \(Spread y) -> [x, y]

casePattern :: Macro (Expr -> Expr)
macro casePattern x = case x of Spread y -> y

newtypeCon :: Macro (Ty -> Decls)
macro newtypeCon t = [d|
    newtype T = Spread t
  |]

newtypeMarked :: Macro (Ty -> Decls)
macro newtypeMarked t = [d|
    newtype T = Spread !t
  |]

gadt :: Macro (Ty -> Decls)
macro gadt t = [d|
    data T where
      Spread :: t -> T
  |]

noField :: Macro (Ty -> Decls)
macro noField t = [d|
    data T = A t | Spread
  |]

twoFields :: Macro (Ty -> Decls)
macro twoFields t = [d|
    data T = Spread t t
  |]

twoMarked :: Macro (Ty -> Decls)
macro twoMarked t = [d|
    data T = Spread !t t
  |]

record :: Macro (Ty -> Decls)
macro record t = [d|
    data T = Spread {x :: t}
  |]

infixCon :: Macro (Ty -> Decls)
macro infixCon t = [d|
    data T = t `Spread` t
  |]

withForall :: Macro (Ty -> Decls)
macro withForall t = [d|
    data T = forall a. Spread (t a)
  |]

withContext :: Macro (Ty -> Decls)
macro withContext t = [d|
    data T = forall a. Show a => Spread (t a)
  |]
