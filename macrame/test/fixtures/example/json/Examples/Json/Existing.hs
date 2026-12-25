{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Records that already exist, read with descOf: once through
-- asRecord, once through the jsonFor wrapper of another module.
module Examples.Json.Existing (User (..), Account (..)) where

import Examples.Json.Consumers (asRecord, deriveFromJSON, deriveToJSON, jsonFor)
import Examples.Json.Value (Text)
import Macrame (descOf)

data User = User { userName :: Text, userAge :: Int }
  deriving (Show, Eq)

expand deriveToJSON (expand asRecord (expand descOf User))
expand deriveFromJSON (expand asRecord (expand descOf User))

expand jsonFor Account
data Account = Account { accountId :: Int }
  deriving (Show, Eq)
