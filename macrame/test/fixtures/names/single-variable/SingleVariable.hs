{-# LANGUAGE TemplateHaskellQuotes #-}

-- 'P = c' builds a name with the spelling of 'c': what 'c' referred to
-- is lost, and the name is resolved here. Here it only compiles.
module SingleVariable where

import Macrame

wrap :: Macro (Con -> Decls)
macro wrap c = [d|
    w :: Maybe Int
    w = P 1
  |]
  where P = c

expand wrap Just
