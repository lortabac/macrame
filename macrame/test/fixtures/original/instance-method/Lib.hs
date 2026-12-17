{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- An instance body: its method binder and signature name the class's
-- method.
module Lib (showing) where

import Macrame (Con, Decls, Macro, Str)

showing :: Macro (Con -> Str -> Decls)
macro showing T s = [d|
    instance Show T where
      show :: T -> String
      show _ = s
  |]
