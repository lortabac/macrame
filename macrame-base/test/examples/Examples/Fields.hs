-- | Uses of fieldNames: on a description read with descOf, and on ones
-- written by hand.
module Examples.Fields
  ( Point (..),
    Size (..),
    Item (..),
    pointFields,
    sizeFields,
    itemFields,
  )
where

import Macrame (descOf)
import Macrame.Base (asRecord, fieldNames)
import Macrame.Shapes (FieldMeta (..), RecordDesc (..))

-- | A point.
data Point = Point {x :: Int, y :: Int}

-- | The fields of a point, read from its declaration.
pointFields :: [String]
pointFields = expand fieldNames (expand asRecord (expand descOf Point))

-- | A size.
data Size = Size {width :: Int, height :: Int}

-- | The fields of a size, from a description written by hand.
sizeFields :: [String]
sizeFields = expand fieldNames (Record Size [width :: Int, height :: Int])

-- | An item, with a field that may be missing.
data Item = Item {label :: String, note :: Maybe String}

-- | The fields of an item, from a description with a tagged field.
itemFields :: [String]
itemFields = expand fieldNames (Record Item [label :: String, note :@ Optional :: String])
