{-# LANGUAGE DerivingVia, TypeFamilies #-}
-- Uses of a macro with wrong kinds where GHC would typecheck a stand-in
-- before the signature, and report the stand-in instead: the plugin
-- reports the signature, and nothing else.
module KindErrorDecls where

import Data.Kind (Type)
import Macrame

t :: Macro (Ty Ty)
macro t = Int

class C a

data D = D (expand t) Int deriving (Show, Eq)

instance C (expand t Int)

instance C (expand t Bool)

instance expand t

newtype N = N Int deriving (Show) via (expand t)

type family F a :: Type

type instance F Int = expand t
