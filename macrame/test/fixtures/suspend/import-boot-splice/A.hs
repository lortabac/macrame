{-# LANGUAGE TemplateHaskell #-}
-- B's macro takes a P, which B sees through a SOURCE import of this
-- module. Here a splice defines P: the plugin can't read it from the
-- source.
module A (P (..), f, y, z) where

import B (x, pair)
import Macrame (Expr)
import Language.Haskell.TH

$(pure [DataD [] (mkName "P") [] Nothing [NormalC (mkName "P") [(Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Expr), (Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Expr)]] []])

f :: Int
f = 1

y :: (Int, Int)
y = x

z :: (Int, Int)
z = expand pair (P 3 4)
