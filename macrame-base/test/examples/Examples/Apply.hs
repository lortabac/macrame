-- | A use of apply. The module imports only the macro: no sorts.
module Examples.Apply (addAll, nothingToApply) where

import Macrame.Base (apply)

-- | The sum of three values, if all are there.
addAll :: Maybe Int -> Maybe Int -> Maybe Int -> Maybe Int
addAll a b c = expand apply (pure (\i j k -> i + j + k)) [a, b, c]

-- | apply with an empty list: just the function.
nothingToApply :: Maybe Int
nothingToApply = expand apply (Just 1) []
