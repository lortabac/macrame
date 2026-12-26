{-# OPTIONS_GHC -fclear-plugins #-}

-- | The shape of a record description, and the metadata tag of a
-- field. Compiled without the plugin.
module Examples.Json.Shapes (RecordDesc (..), FieldMeta (..)) where

import Macrame (Con, Field)

-- | A record: its name and its fields.
data RecordDesc = Record Con [Field]

-- | What a field can be tagged with.
data FieldMeta = Optional
