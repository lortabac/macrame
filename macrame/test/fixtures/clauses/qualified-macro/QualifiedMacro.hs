-- This fixture only shows that the plugin says nothing about a
-- qualified 'macro' or 'expand': the messages are all GHC's.
module QualifiedMacro where

import qualified Data.List as M

x :: Int
x = M.macro

y :: Int
y = M.expand
