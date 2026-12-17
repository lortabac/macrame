-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-# LANGUAGE OverloadedStrings #-}

-- OverloadedStrings is on here only: the literal of the body is
-- overloaded here.
module App (Name (..), n) where

import Data.String (IsString (..))
import Lib (greeting)

newtype Name = Name String

instance IsString Name where
  fromString = Name

n :: Name
n = expand greeting
