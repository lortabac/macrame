{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- spread and Spread used as names in clauses: one macro per case.
module Reserved where

import Macrame
import qualified Prelude as L

data Tag = Note

data Opt = Opt Con

opt :: Macro (Opt -> Expr)
macro opt (Opt c) = c

one :: Macro (Expr -> Expr)
macro one x = x

inExpression :: Macro (Expr -> Expr)
macro inExpression x = [x, spread]

inType :: Macro (Ty -> Ty)
macro inType t = [t| Either t spread |]

lambda :: Macro (Expr -> Expr)
macro lambda x = \spread -> x

letBinding :: Macro (Expr -> Expr)
macro letBinding x = let spread = x in 1

declaration :: Macro (Expr -> Decls)
macro declaration x = [d|
    spread = x
  |]

asTag :: Macro (Expr -> Expr)
macro asTag x = x :@ Spread

atShape :: Macro Expr
macro atShape = expand opt (Opt Spread)

twoArguments :: Macro (Expr -> Expr)
macro twoArguments x = case x of Spread a b -> [a, b]

macroName :: Macro (Expr -> Expr)
macro macroName x = expand spread x

placeholder :: Macro (Var -> Expr)
macro placeholder v = 1
  where spread = v

operand :: Macro (Var -> Decls)
macro operand v = [d|
    name = 1
  |]
  where name = spread ++ v

labels :: Macro (Ty -> Decls)
macro labels t = [d|
    data T = T {spread, x :: t}
  |]

qualified :: Macro (Expr -> Expr)
macro qualified x = L.spread x

dot :: Macro (Expr -> Expr)
macro dot r = r.spread

projection :: Macro (Expr -> Expr)
macro projection rs = map (.spread) rs
