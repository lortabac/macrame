{-# LANGUAGE TemplateHaskellQuotes #-}

-- A naked line belongs to the segment before it.
module UseInSpliceSegment where

import Macrame

m1 :: Macro (Var -> Decls)
macro m1 _x = [d| |]

expand m1 x

expand m2 x

m2 :: Macro (Var -> Decls)
macro m2 _x = [d| |]
