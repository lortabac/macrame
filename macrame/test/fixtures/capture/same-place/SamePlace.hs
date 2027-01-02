{-# LANGUAGE TemplateHaskell #-}

-- Names written at the same file, line and column as something else. One
-- name of each macro is captured: one error for each.
module SamePlace where

import Language.Haskell.TH (integerL, litE)
import Macrame

x :: Int
x = 99

-- The x at the same place as the captured one is free.
free :: Macro (Var -> Expr)
macro free v =
{-# LINE 7 "Gen.x" #-}
   x
   + (\v ->
{-# LINE 7 "Gen.x" #-}
   x
   ) 1
{-# LINE 23 "SamePlace.hs" #-}

-- At the place of the captured x there is also a local variable.
local :: Macro (Var -> Expr)
macro local v = x +
{-# LINE 7 "Gen.x" #-}
   (\x -> x) 1
   + (\v ->
{-# LINE 7 "Gen.x" #-}
          x
   ) 1
{-# LINE 34 "SamePlace.hs" #-}

-- At the place of the captured x there is also a binder.
binder :: Macro (Var -> Expr)
macro binder v = x +
{-# LINE 7 "Gen.x" #-}
   (\x -> 1) 1
   + (\v ->
{-# LINE 7 "Gen.x" #-}
     x
   ) 1
{-# LINE 45 "SamePlace.hs" #-}

-- At the place of the captured x there is also a splice.
splice :: Macro (Var -> Expr)
macro splice v = x +
{-# LINE 7 "Gen.x" #-}
   $(litE (integerL 1))
   + (\v ->
{-# LINE 7 "Gen.x" #-}
     x
   ) 1
{-# LINE 56 "SamePlace.hs" #-}

-- At the place of the captured xx there is also an instance method. The
-- last LINE is for GHC: it wants the instance to end in the file it starts in.
class C a where
  op :: Int -> a -> Int

data T = T

xx :: Int
xx = 99

method :: Macro (Var -> Decls)
macro method v = [d|
    instance C T where {
{-# LINE 7 "Gen.x" #-}
    op v _ =
{-# LINE 7 "Gen.x" #-}
    xx
{-# LINE 75 "SamePlace.hs" #-}
    }
  |]

f1, f2, f3, f4 :: Int
f1 = expand free x
f2 = expand local x
f3 = expand binder x
f4 = expand splice x

expand method xx
