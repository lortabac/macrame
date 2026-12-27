{-# LANGUAGE TemplateHaskell #-}
-- A use in a splice an expansion generates, with the clause's name
-- defined by the output of a later generated splice.
module DefinedByGeneratedSpliceOutput where

import Language.Haskell.TH (mkName, normalB, valD, varE, varP)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro (Expr -> Decls)
macro gen e = [d|
    pure (const [] e)
    sequence [valD (varP (mkName "mySum")) (normalB (varE 'not)) []]
  |]

expand gen (let mySum = length in expand sumOf [1 :: Int, 2])
