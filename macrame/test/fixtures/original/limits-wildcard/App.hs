{-# LANGUAGE RecordWildCards #-}
-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- The construction R {..} of the body is left as written. Here R is
-- only a type, so GHC rejects it as a term.
module App (w) where

import Lib (R, wild)

w :: R
w = expand wild
