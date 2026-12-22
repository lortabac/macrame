{-# LANGUAGE StandaloneKindSignatures, TypeApplications #-}
-- Type stand-ins in kind positions, without DataKinds: GHC's renamer
-- accepts the stand-in there, so only the signature is reported.
module KindPositions where

import Data.Kind (Type)
import Macrame

t :: Macro (Ty -> Tyy)
macro t a = a

type Q :: expand t Type
data Q

data R (a :: expand t Type) = R

f :: forall (a :: expand t Type). Int
f = 1

data Pr (a :: k) = Pr
type W = Pr @(expand t Type) Int
