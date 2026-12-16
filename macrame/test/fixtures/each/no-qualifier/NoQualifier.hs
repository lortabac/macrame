{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- An equation or alternative loop needs a qualifier: one macro per
-- case.
module NoQualifier where

import Macrame

equation :: Macro Decls
macro equation = [d|
    each f x = x
  |]

alternative :: Macro Expr
macro alternative = \case
  Each C -> 1
