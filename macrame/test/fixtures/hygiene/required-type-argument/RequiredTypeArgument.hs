{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE RequiredTypeArguments #-}

-- A binder used as a type keeps its name.
module RequiredTypeArgument where

import Foreign.Storable (Storable, sizeOf)
import Macrame

sized :: Macro (Var -> Decls)
macro sized v = [d|
    v :: forall a -> Storable a => Int
    v a = sizeOf (undefined :: a)
  |]

expand sized sizeOfT

n :: Int
n = sizeOfT Int
