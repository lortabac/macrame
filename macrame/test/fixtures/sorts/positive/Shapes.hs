-- Shapes and synonyms, no macros.
module Shapes where

import Macrame (Con, Expr, Field)

data RecordDesc = Record Con [Field]

type Pair a = (a, a)

type Exprs = [Expr]
