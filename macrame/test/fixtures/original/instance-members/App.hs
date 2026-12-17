{-# LANGUAGE TypeFamilies #-}
-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- Nothing of the classes is imported here.
module App (A (..), B (..), C (..)) where

import Ambiguous (listy)
import Hidden (showing)
import Qualified (listyQ)

data A = A

data B = B

data C = C

expand listy A

expand listyQ B

expand showing C
