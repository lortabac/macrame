{-# LANGUAGE TemplateHaskellQuotes #-}

-- The variables of a type body are copied as written.
module WithEnv where

import Macrame

withEnv :: Macro (Ty -> Ty)

macro withEnv t = [t| env -> t |]

ask :: expand withEnv Int
ask _ = 1

both :: (Int, Int)
both = (ask True, ask 'c')

-- The env of the body is the env of the signature: no renaming.
g :: env -> expand withEnv env
g _ _ = undefined
