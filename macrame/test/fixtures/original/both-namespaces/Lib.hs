{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- An uppercase name looked up both as a type and as a constructor.
module Lib (make, onTy, onCode) where

import Data.Proxy (Proxy (..))
import Macrame

data Wrapper = Wrapper Int

data Flag = On

-- Wrapper lands as a type and as a constructor.
make :: Macro Decls
macro make = [d|
    expand both Wrapper
  |]

both :: Macro (Con -> Decls)
macro both T = [d|
    mkIt :: Int -> T
    mkIt = T
  |]

-- A promoted constructor, as a name and in code.
onTy :: Macro Ty
macro onTy = On

onCode :: Macro Decls
macro onCode = [d|
    p :: Proxy 'On
    p = Proxy
  |]
