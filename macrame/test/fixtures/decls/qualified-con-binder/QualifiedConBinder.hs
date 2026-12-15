{-# LANGUAGE TemplateHaskellQuotes #-}

-- A qualified constructor at a data declaration: ArgumentNotAName,
-- quoting the head variable at the binder.
module QualifiedConBinder where

import Macrame
import qualified Prelude as M

unitTypes :: Macro ([Con] -> Decls)
macro unitTypes [] = [d| |]
macro unitTypes (N : ns) = [d|
    data N = N
    expand unitTypes ns
  |]

expand unitTypes [M.Red]
