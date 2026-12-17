{-# LANGUAGE TemplateHaskellQuotes #-}

-- The method is hidden here and another show is defined. The binder
-- is left as written and resolved at the use, as the class's method.
module Hidden (showing, show) where

import Macrame (Con, Decls, Macro)
import Prelude hiding (show)

show :: Int -> String
show _ = "mine"

showing :: Macro (Con -> Decls)
macro showing T = [d|
    instance Show T where
      show _ = "a T"
  |]
