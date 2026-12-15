{-# LANGUAGE TemplateHaskell #-}

-- A real splice between the uses and the type of the tag still cuts.
module SegmentRealSplice where

import Macrame

m :: Macro (Var -> Decls)
macro m _x = [d| |]

tagged :: Macro (Expr -> Var -> Decls)
macro tagged _e _x = [d| |]

expand m a

expand tagged (1 :@ Opt) b

$(pure [])

data Meta = Opt
