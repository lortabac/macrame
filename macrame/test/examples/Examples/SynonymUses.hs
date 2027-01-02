{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | Uses of the macros of "Examples.Synonyms".
module Examples.SynonymUses (synonyms) where

import Examples.Synonyms
import Prelude hiding (maxBound)

-- | The generated pattern synonyms, each way.
synonyms :: Bool
synonyms =
  [Parameter 1, ImportedParameter 1, Lambda 1, ImportedLambda 1, Group 1]
    == replicate 5 (Box 1)
    && [n | Parameter n <- [Box 1]] == [1]
    && [n | ImportedParameter n <- [Box 1]] == [1]
    && [n | Viewed n <- [Box 1]] == [2]
    && Mixed 1 == Box 100
    && MixedHere 1 == Box 100

expand parameter Parameter

expand importedParameter ImportedParameter

expand lambda Lambda

expand importedLambda ImportedLambda

expand group Group

expand viewed Viewed

expand mixed Mixed
