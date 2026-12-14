{-# LANGUAGE TemplateHaskellQuotes #-}

-- Two hand-written equations stay two, even with nothing left between
-- them: GHC reports them.
module WrittenEquations where

import Macrame

nothing :: Macro Decls
macro nothing = [d| |]

f :: Int -> Int
f 0 = 1
expand nothing
f n = n
