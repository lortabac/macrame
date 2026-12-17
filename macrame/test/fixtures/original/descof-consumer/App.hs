-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

module App (User (..), getName) where

import Lib (firstField)
import Macrame (descOf)

data User = User {userName :: String}

getName :: User -> String
getName = expand firstField (expand descOf User)
