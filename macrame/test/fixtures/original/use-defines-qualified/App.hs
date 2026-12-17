-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module App (helper, check) where

import Lib (mk)

expand mk
