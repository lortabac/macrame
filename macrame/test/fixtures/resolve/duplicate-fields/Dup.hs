{-# LANGUAGE DuplicateRecordFields #-}

module Dup where

import qualified DF1
import qualified DF1 as A (T (MkT, f))
import qualified DF2
import qualified DF2 as B (f)
import qualified DF1 as I
import qualified DF2 as I
import Macrame (Expr, Macro)

-- Two local types with a field f: each field is named after its
-- type's first constructor.
data L1 = MkL1 {f :: Int}

data L2 = MkL2 {f :: Int}

ambiguousFields :: Macro Expr

macro ambiguousFields = (Dup.f, I.f)

oneField :: Macro Expr

macro oneField = (A.f, B.f, DF1.f, DF2.f)

mk :: DF1.T
mk = A.MkT {A.f = 1}

get :: DF2.U -> Int
get = B.f
