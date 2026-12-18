-- Two tags to import.
module Tags (Meta (..)) where

import Macrame (Str)

data Meta = Opt | Key Str
