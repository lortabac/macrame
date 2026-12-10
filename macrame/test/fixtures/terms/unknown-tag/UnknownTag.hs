{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- Tags that are not data constructors in scope, or can't be tags.
module UnknownTag where

import Macrame (Expr, Macro, Ty)
import Others

data Meta = Optional

pattern P :: Meta
pattern P = Optional

data family DF a

data instance DF Int = DI Expr

f :: Macro (Expr -> Expr)
macro f x = x

g :: Macro (Ty -> Ty)
macro g t = [t| t |]

misspelled = expand f (x :@ Optionl)

qualifier = expand f (x :@ Q.Optional)

localSynonym = expand f (x :@ P)

importedSynonym = expand f (x :@ IP)

localInstance = expand f (x :@ DI)

importedInstance = expand f (x :@ IDI)

inType :: expand g (Int :@ Optionl)
inType = 1
