{-# LANGUAGE TemplateHaskellQuotes #-}

-- Names in the pragmas of a body are substituted. The messages of
-- DEPRECATED and WARNING are not, nor a name quoted in one.
module BodyPragmas where

import Macrame

inc :: Macro (Var -> Decls)
macro inc v = [d|
    v :: (Num a) => a -> a
    v n = n + 1
    {-# INLINE v #-}
    {-# DEPRECATED v "v is old" #-}
    w :: (Num a) => a -> a
    w n = n * 2
    {-# SPECIALISE w :: Int -> Int #-}
    {-# WARNING w "use 'v' instead" #-}
  |]
  where
    w = "twice" ++ capitalize v

expand inc next
