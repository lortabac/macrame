{-# LANGUAGE TemplateHaskellQuotes #-}

-- The function of an equation loop is a binder: a qualified name can't
-- land there.
module EquationDefinition where

import Macrame

zeros :: Macro ([Var] -> Decls)
macro zeros fs = [d|
    each f x | f <- fs = x - x
  |]

expand zeros [Prelude.id]
