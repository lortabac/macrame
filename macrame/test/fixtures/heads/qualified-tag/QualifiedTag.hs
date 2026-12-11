-- A tag at a shape, written with the qualifier of a qualified import.
-- The first clause reads; the second is the tag of the shape with one
-- field missing, so its only error is the number of fields.
module QualifiedTag where

import Macrame (Expr, Macro)
import qualified Shapes

m :: Macro (Shapes.RecordDesc -> Expr)
macro m (Shapes.Record T _fs) = 1
macro m (Shapes.Record T) = 2
