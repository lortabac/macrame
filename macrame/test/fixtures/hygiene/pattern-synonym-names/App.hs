{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- No x and no words in scope here.
module App where

import Lib
import Prelude hiding (words)

expand parameters Parameter ParameterImported

expand infixForm Infix

expand implicit Implicit

expand fields Fields

expand equations Equations

expand viewPattern View

expand lambda Lambda LambdaImported

expand letGroup Let

expand whereGroup Where

expand alternative Alternative

expand statements Statements

expand comprehension Comprehension

expand puns Pun PunInPattern

expand wildcard Wildcard

expand inExpand InExpand

expand asVar AsVar

expand inLoop InLoop [1, 2]

expand mixed Mixed MixedImported
