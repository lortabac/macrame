{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

-- A pattern synonym and a data family instance, in a module without
-- macros.
module Others where

import Macrame (Expr)

data Two = Two Expr

pattern IP :: Expr -> Two
pattern IP e = Two e

data family IF a

data instance IF Int = IDI Expr
