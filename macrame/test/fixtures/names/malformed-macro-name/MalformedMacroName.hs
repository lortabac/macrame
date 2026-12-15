-- Built names that are not valid, of the wrong case, or reserved.
module MalformedMacroName where

import Macrame

build :: Macro (Str -> Var)
macro build s = p
  where p = s

buildC :: Macro (Str -> Con)
macro buildC s = P
  where P = s

a1 :: Int
a1 = expand build "get-x"

a2 :: Int
a2 = expand build ""

a3 :: Int
a3 = expand build "1a"

a4 :: Int
a4 = expand build "foo#"

a5 :: Int
a5 = expand build "Size"

a6 :: Int
a6 = expand buildC "size"

a7 :: Int
a7 = expand build "type"

a8 :: Int
a8 = expand build "forall"

a9 :: Int
a9 = expand build "macro"

a10 :: Int
a10 = expand build "expand"

a11 :: Int
a11 = expand build "_"

-- A built-in constructor gives text that is not a name.
buildFrom :: Macro (Con -> Con)
macro buildFrom c = P
  where P = c

a12 :: Int
a12 = expand buildFrom (,)
