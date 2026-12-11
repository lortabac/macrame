{-# LANGUAGE PatternSynonyms #-}

-- A shape and a pattern synonym, in a module without macros.
module Others where

import Macrame (Expr)

data Two = Two Expr

pattern IP :: Expr -> Two
pattern IP e = Two e
