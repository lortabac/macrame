{-# LANGUAGE NoFieldSelectors #-}

-- One use generates the field and uses id: no other use generates it.
-- Without field selectors, GHC takes Prelude's id.
module App where

import Desc (item)
import Gen

expand derive (expand item)
