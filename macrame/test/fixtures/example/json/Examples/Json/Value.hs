{-# OPTIONS_GHC -fclear-plugins #-}

-- | A small stand-in for aeson: a JSON value, two classes and the
-- functions the JSON consumers name. Compiled without the plugin.
module Examples.Json.Value
  ( Value (..),
    Key (..),
    Text,
    Object,
    Pair,
    Parser,
    ToJSON (..),
    FromJSON (..),
    object,
    (.=),
    (.:),
    (.:?),
    withObject,
    parse,
  )
where

import Data.String (IsString (..))

-- | Text, as a plain string.
type Text = String

-- | The key of an object field.
newtype Key = Key String
  deriving (Eq, Show)

instance IsString Key where
  fromString = Key

-- | A JSON value.
data Value
  = Object Object
  | String Text
  | Number Int
  | Null
  deriving (Eq, Show)

-- | The fields of an object, in order.
type Object = [Pair]

-- | One field of an object.
type Pair = (Key, Value)

-- | A parser: a value or an error.
newtype Parser a = Parser (Either String a)

instance Functor Parser where
  fmap f (Parser r) = Parser (fmap f r)

instance Applicative Parser where
  pure = Parser . Right
  Parser f <*> Parser x = Parser (f <*> x)

instance Monad Parser where
  Parser r >>= k = Parser (r >>= \x -> let Parser r' = k x in r')

-- | Run a parser.
parse :: (Value -> Parser a) -> Value -> Either String a
parse p v = let Parser r = p v in r

-- | Types that turn into JSON.
class ToJSON a where
  toJSON :: a -> Value

-- | Types that can be read from JSON.
class FromJSON a where
  parseJSON :: Value -> Parser a

instance ToJSON Int where
  toJSON = Number

instance ToJSON [Char] where
  toJSON = String

instance (ToJSON a) => ToJSON (Maybe a) where
  toJSON = maybe Null toJSON

instance FromJSON Int where
  parseJSON (Number n) = pure n
  parseJSON v = Parser (Left ("not a number: " ++ show v))

instance FromJSON [Char] where
  parseJSON (String s) = pure s
  parseJSON v = Parser (Left ("not a string: " ++ show v))

-- | An object.
object :: [Pair] -> Value
object = Object

-- | A field of an object.
(.=) :: (ToJSON v) => Key -> v -> Pair
k .= v = (k, toJSON v)

infixr 8 .=

-- | A field that must be there.
(.:) :: (FromJSON a) => Object -> Key -> Parser a
o .: k = case lookup k o of
  Just v -> parseJSON v
  Nothing -> Parser (Left ("missing key: " ++ show k))

-- | A field that can be missing or null.
(.:?) :: (FromJSON a) => Object -> Key -> Parser (Maybe a)
o .:? k = case lookup k o of
  Nothing -> pure Nothing
  Just Null -> pure Nothing
  Just v -> Just <$> parseJSON v

-- | Read an object.
withObject :: String -> (Object -> Parser a) -> Value -> Parser a
withObject _ f (Object o) = f o
withObject name _ v = Parser (Left (name ++ ": not an object: " ++ show v))
