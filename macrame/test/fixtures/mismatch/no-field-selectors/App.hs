{-# LANGUAGE NoFieldSelectors #-}
-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Without field selectors the generated field id is not a value: the
-- id of first can only be Prelude's.
module App where

import Desc (item)
import Gen

expand record (expand item)

expand firstField (expand item)
