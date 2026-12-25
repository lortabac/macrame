{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The description of a record, and its four uses. FieldSelectors:
-- the examples suite turns them off, and the generated instances use
-- them.
module Examples.Json.User (User (..), user, columns) where

import Examples.Json.Consumers
import Examples.Json.Shapes (FieldMeta (..), RecordDesc (..))
import Examples.Json.Value (Text)
import Macrame (Macro)

user :: Macro RecordDesc
macro user = Record User [userName :: Text, userAge :@ Optional :: Int]

expand record (expand user)
expand deriveToJSON (expand user)
expand deriveFromJSON (expand user)

columns :: [String]
columns = expand fieldNames (expand user)
