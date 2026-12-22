-- A cycle of type synonyms in a signature is the plugin's own error.
-- GHC would typecheck the field with a deriving clause first.
module CycleError where

import Macrame (Macro)

type A = B

type B = A

cyclic :: Macro A
macro cyclic = 1

data D = D (expand cyclic) deriving (Show)
