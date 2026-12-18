-- Only the qualified import of Tags is used: GHC reports the other.
module AppT (x) where

import Lib (plain)
import qualified Tags as T
import Tags (Meta (..))

x :: Int
x = expand plain (1 :@ T.Opt)
