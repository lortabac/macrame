{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fplugin-opt=Macrame:resolve-all #-}

-- | A top-level splice cuts the module in two. A name sees the
-- definitions of its own part and of the earlier ones, for the plugin
-- as for GHC. With resolve-all, any difference fails the build.
module Examples.Splices (T (..), U (..), before, after, generated, x, y, z) where

import Macrame (Expr, Macro)

data T = T

-- | U is defined after the splice, so not in scope here.
before :: Macro Expr

macro before = U

-- The splice generates a declaration, so the next group starts at the
-- splice's position.
$( [d|
     generated :: Int
     generated = 1
     |]
 )

data U = U

x :: T
x = T

y :: T
y = Examples.Splices.T

z :: U
z = U

-- | Sees both sides of the splice.
after :: Macro Expr

macro after = (T, U)
