{-# LANGUAGE DataKinds, ExplicitNamespaces, RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
-- Every row of the reading and place tables that is checked today, in
-- uses. No message, even with -Werror. The test plugin drops the
-- declaration lines, which are not expanded yet.
module Use where
import Language.Haskell.TH (Dec, Q)
import Lib
import qualified Lib as L
import Macrame (Macro, Ty)
localTy :: Macro Ty
macro localTy = [t| Int |]
x0 :: Int
x0 = 1
e1 :: (Int, Int)
e1 = expand swap (1, 2)
e2 :: Bool
e2 = expand allOf [1, 2]
e3 :: Bool
e3 = expand allOf (x0 : expand tailOf x0)
e4 :: Int
e4 = expand unitArg ()
e5 :: Int
e5 = expand firstOf (x0 :: Int)
e6 :: Int
e6 = expand describe (Record User [Field name String])
e7 :: Int
e7 = expand describe (Record User [Field age (type (Maybe Int))])
e8 :: Int
e8 = expand f (x0 + 1)
e9 :: Int
e9 = expand f (expand answer)
e10 :: String
e10 = expand greet "hi"
e11 :: Int
e11 = expand applyTo 1 f
e12 :: Int
e12 = expand applyTo 1 L.f
e13 :: (Int, Int)
e13 = expand L.swap (1, 2)
e14 :: Int
e14 = expand describe (expand user)
e15 :: Bool
e15 = expand allOf [expand answer, 2]
e16 :: Int
e16 = expand named x0
e17 :: Int
e17 = expand named Prelude.maxBound
e18 :: Int
e18 = expand tagged (x0 :@ Key "k")
t1 :: expand typeOf (userAge :: Int)
t1 = undefined
t2 :: expand g (Maybe Int)
t2 = undefined
t3 :: expand k 3
t3 = undefined
t4 :: expand k "s"
t4 = undefined
t5 :: expand k x
t5 = undefined
t6 :: expand recordTy (Record User [Field name Int, Field age Bool])
t6 = undefined
t7 :: expand L.g Int
t7 = undefined
t8 :: expand g (expand g Int)
t8 = undefined
t9 :: expand conTy Bool
t9 = undefined
t10 :: expand localTy
t10 = undefined
r :: Q [Dec]
r = [d|
  expand counter inQuote
  |]
expand counter limit
expand enum Color [Red, Green]
e19 :: (Int, Int)
e19 = expand applyPoly (1, 2) swap
e20 :: Int
e20 = expand samePoly (expand answer)
e21 :: (Int, Int)
e21 = expand swap (expand pairPoly (expand answer))
t11 :: expand applyPoly Int g
t11 = undefined
