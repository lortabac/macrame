module App (User (..), getName) where

import Lib (firstField)
import Macrame (descOf)

data User = User {userName :: String}

getName :: User -> String
getName = expand firstField (expand descOf User)
