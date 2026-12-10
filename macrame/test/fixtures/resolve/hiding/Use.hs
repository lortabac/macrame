{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Use where

import H1 hiding (C)
import H2 hiding (T)
import H3 hiding ((:+))
import H4 hiding (type X)
import H5 hiding (Other)
import Macrame (Expr, Macro, Ty)

-- Hidden: not in scope for the plugin nor for GHC. 'hiding (type X)'
-- hides the constructor X too.
hiddenValues :: Macro Expr

macro hiddenValues = (C, T, (:+), X, Other)

hiddenTypes :: Macro Ty

macro hiddenTypes = [t| (C, T, X, Other) |]

box :: Box
box = D

p :: Maybe P
p = Nothing

only :: Only
only = Only
