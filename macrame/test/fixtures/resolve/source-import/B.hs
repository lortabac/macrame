module B where

import {-# SOURCE #-} A (T)

f :: T -> T
f t = t
