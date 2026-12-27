-- | Shapes and metadata tags that macros of different packages share.
--
-- A shape is a data type that a macro takes apart. Its constructors are
-- the tags. Declared here so that consumers from different packages
-- agree on them.
module Macrame.Shapes
  ( -- * Shapes
    RecordDesc (..),

    -- * Metadata
    FieldMeta (..),
  )
where

import Macrame (Con, Field)

-- | A record type with one constructor of the same name: the name and
-- the fields. Positional, so that macros match it as @Record T fields@.
--
-- > user :: Macro RecordDesc
-- > macro user = Record User [userName :: Text, userAge :: Int]
data RecordDesc = Record Con [Field]

-- | Tags for a field, written after @:\@@.
data FieldMeta
  = -- | The field may be missing. A consumer can give it a 'Maybe'
    -- type, or parse it with a default.
    Optional
