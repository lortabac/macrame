{-# LANGUAGE TemplateHaskellQuotes #-}

-- A value binder of a declaration body can't take a qualified name.
module ArgumentNotAName where

import Macrame
import qualified Prelude as M

def :: Macro (Var -> Ty -> Expr -> Decls)
macro def name ty val = [d|
    name :: ty
    name = val
  |]

expand def M.limit Int 1
