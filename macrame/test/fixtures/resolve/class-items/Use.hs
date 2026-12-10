{-# LANGUAGE TypeFamilies #-}

module Use where

import CA (K (..))
import CB (G)
import CD (H (..))
import qualified CC as Q (M)
import Macrame (Expr, Macro)

withK :: (K a) => a -> F a -> Int
withK a _ = m a

-- An associated type imported alone, without its class.
withG :: G Int -> ()
withG _ = ()

-- The same with (..): GHC imports H, though it is only a child.
withH :: H Int -> ()
withH _ = ()

withM :: (Q.M a) => a -> ()
withM _ = ()

-- The method is not imported.
noMethod :: Macro Expr

macro noMethod = Q.o
