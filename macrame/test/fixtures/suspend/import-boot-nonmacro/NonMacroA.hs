{-# LANGUAGE TemplateHaskell #-}
-- pair is a plain value of NonMacroB whose type is a P of this module,
-- which a splice defines. It is not a macro, so that is the error, not
-- the type the plugin can't read.
module NonMacroA (P (..), f, y, z) where

import Language.Haskell.TH
import Macrame (Expr)
import NonMacroB (pair, x)

$(pure [DataD [] (mkName "P") [] Nothing [NormalC (mkName "P") [(Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Expr), (Bang NoSourceUnpackedness NoSourceStrictness, ConT ''Expr)]] []])

f :: Int
f = 1

y :: (Int, Int)
y = x

z :: (Int, Int)
z = expand pair
