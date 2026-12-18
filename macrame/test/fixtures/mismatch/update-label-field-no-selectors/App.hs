{-# LANGUAGE NoFieldSelectors #-}

-- Without selectors a generated field is still a field: it could take
-- the place of the update label.
module App where

import Lib (R, bumped, defField)

expand defField

v :: R
v = expand bumped
