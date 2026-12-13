-- Uses of macros of another module, compiled in the same session.
-- The imports serve only macros: marking them used is a later task.
module Use where

import Lib
import qualified Lib as L
import Macrame (Expr, Macro)

a :: (Char, Int)
a = expand swap (1 :: Int, 'c')

p, q :: Bool
p = True
q = 1 < (2 :: Int)

b :: Bool
b = expand L.allOf [p, q]

x :: Int
x = 3

c :: Int
c = expand double (expand L.double x)

t :: expand pairOf Int
t = (1, 2)

m :: Bool
m = expand check (x :@ Opt)

d :: Maybe Int
d = expand describe (Desc Just 1)

-- A body of this module that expands a macro of Lib.
mine :: Macro (Expr -> Expr)
macro mine v = expand Lib.dup v

y :: (Int, Int)
y = expand mine 1

-- A body of this module that passes a macro of Lib by name.
viaName :: Macro (Expr -> Expr)
macro viaName v = expand applyTo v L.double

z :: Int
z = expand viaName 2
