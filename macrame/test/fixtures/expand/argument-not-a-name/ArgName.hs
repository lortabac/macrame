-- A binder can't take a qualified name.
module ArgName where

import Macrame (Expr, Macro, Var)
import qualified Prelude as P
import Prelude (Int)

lam :: Macro (Var -> Expr)
macro lam v = \v -> v

letIn :: Macro (Var -> Expr)
macro letIn v = let v = 1 in v

y :: Int
y = 1

ok :: Int -> Int
ok = expand lam y

ok2 :: Int
ok2 = expand letIn y

bad :: Int -> Int
bad = expand lam P.id

bad2 :: Int
bad2 = expand letIn P.id
