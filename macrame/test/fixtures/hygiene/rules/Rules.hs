{-# LANGUAGE TemplateHaskellQuotes #-}

-- The binders of a rule scope over both sides, and are renamed.
module Rules where

import Macrame

ruled :: Macro (Var -> Decls)
macro ruled v = [d|
    v :: Int -> Int
    v n = n + 1
    {-# NOINLINE v #-}
    {-# RULES "v/v" forall k. v (v k) = k + 2 #-}
  |]

expand ruled next
