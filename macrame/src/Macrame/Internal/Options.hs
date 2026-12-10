-- | The plugin's options, given as @-fplugin-opt=Macrame:...@.
--
-- See Note [Plugin options].
module Macrame.Internal.Options
  ( -- * Types
    Options (..),
    LimitOption (..),
    SwitchOption (..),
    WarningOption (..),
    OptionError (..),
    UnknownOption (..),
    MissingValue (..),
    UnexpectedValue (..),
    BadNumber (..),

    -- * Operations
    defaultOptions,
    parseOptions,
    warningOn,
    limitValue,

    -- * Names
    limitName,
    switchName,
    optionNames,
  )
where

import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (mapMaybe)

{- Note [Plugin options]

Each option is one -fplugin-opt=Macrame:<option>:

- max-depth=<n>, max-expansions=<n>, max-nodes=<n>: limits on expansion.
  The value is a positive decimal number, at most maxBound :: Int. No
  sign, no underscores, no zero.
- dump-expansions: print each module after expansion.
- no-warn-generated-name-mismatch, no-warn-metadata-operator: turn off
  the two warnings that have no GHC flag.
- resolve-all: for the plugin's own tests. The plugin resolves every
  qualified or uppercase name of the module and compares each with
  GHC. It only makes compiling slower. The "Unknown option" message
  does not list it.

Switches take no value. If an option is given twice, the last value
wins: GHC passes the options in command-line order, so a module's
OPTIONS_GHC overrides the component's options.

Every bad option is reported, not just the first one.
-}

-- | The options, after parsing.
data Options = Options
  { -- | How deep expansions can nest.
    maxDepth :: Int,
    -- | How many expansions one outermost use can cause.
    maxExpansions :: Int,
    -- | How many syntax nodes a term can have during expansion.
    maxNodes :: Int,
    -- | Print each module after expansion.
    dumpExpansions :: Bool,
    -- | Whether the GeneratedNameMismatch warning is on.
    warnGeneratedNameMismatch :: Bool,
    -- | Whether the MetadataOperatorInScope warning is on.
    warnMetadataOperator :: Bool,
    -- | Resolve every qualified or uppercase name and compare with GHC.
    resolveAll :: Bool
  }
  deriving (Eq, Show)

-- | An option that takes a number.
data LimitOption = MaxDepth | MaxExpansions | MaxNodes
  deriving (Eq, Show, Enum, Bounded)

-- | A warning that has no GHC flag, so an option turns it off.
data WarningOption = WarnGeneratedNameMismatch | WarnMetadataOperator
  deriving (Eq, Show, Enum, Bounded)

-- | An option that takes no value.
data SwitchOption = DumpExpansions | NoWarn WarningOption | ResolveAll
  deriving (Eq, Show)

-- | A bad option.
data OptionError
  = UnknownOption UnknownOption
  | -- | A limit without @=<n>@.
    MissingValue MissingValue
  | -- | A switch with @=<value>@.
    UnexpectedValue UnexpectedValue
  | -- | A limit whose value is not a positive decimal number.
    NotAPositiveNumber BadNumber
  | -- | A limit whose value doesn't fit in an 'Int'.
    TooLarge BadNumber
  deriving (Eq, Show)

-- | An option the plugin doesn't know: the part before @=@.
newtype UnknownOption = MkUnknownOption {option :: String}
  deriving (Eq, Show)

-- | A limit given without a value.
newtype MissingValue = MkMissingValue {limit :: LimitOption}
  deriving (Eq, Show)

-- | A switch given a value.
data UnexpectedValue = MkUnexpectedValue {switch :: SwitchOption, value :: String}
  deriving (Eq, Show)

-- | A limit and the bad value it was given.
data BadNumber = BadNumber {limit :: LimitOption, value :: String}
  deriving (Eq, Show)

-- | The options when none is given.
defaultOptions :: Options
defaultOptions =
  Options
    { maxDepth = 1000,
      maxExpansions = 100000,
      maxNodes = 1000000,
      dumpExpansions = False,
      warnGeneratedNameMismatch = True,
      warnMetadataOperator = True,
      resolveAll = False
    }

-- | Parse the options, in command-line order. See Note [Plugin options].
parseOptions :: [String] -> Either (NonEmpty OptionError) Options
parseOptions args = case nonEmpty (mapMaybe problem parsed) of
  Just es -> Left es
  Nothing -> Right (foldl set defaultOptions [s | Right s <- parsed])
  where
    parsed = map parseOne args
    problem = either Just (const Nothing)

-- | One good option.
data Setting = SetLimit LimitOption Int | SetSwitch SwitchOption

parseOne :: String -> Either OptionError Setting
parseOne arg = case (lookup key limits, lookup key switches, rest) of
  (Just l, _, '=' : v) -> SetLimit l <$> number l v
  (Just l, _, _) -> Left (MissingValue (MkMissingValue l))
  (_, Just s, "") -> Right (SetSwitch s)
  (_, Just s, _ : v) -> Left (UnexpectedValue (MkUnexpectedValue s v))
  _ -> Left (UnknownOption (MkUnknownOption key))
  where
    (key, rest) = break (== '=') arg
    limits = [(limitName l, l) | l <- [minBound ..]]
    switches = [(switchName s, s) | s <- allSwitches]

number :: LimitOption -> String -> Either OptionError Int
number l v
  | null v || not (all isDigit v) = Left (NotAPositiveNumber bad)
  | n == 0 = Left (NotAPositiveNumber bad)
  | n > toInteger (maxBound :: Int) = Left (TooLarge bad)
  | otherwise = Right (fromInteger n)
  where
    bad = BadNumber {limit = l, value = v}
    -- Only forced once v is known to be digits.
    n = read v :: Integer

set :: Options -> Setting -> Options
set o s = case s of
  SetLimit MaxDepth n -> o {maxDepth = n}
  SetLimit MaxExpansions n -> o {maxExpansions = n}
  SetLimit MaxNodes n -> o {maxNodes = n}
  SetSwitch DumpExpansions -> o {dumpExpansions = True}
  SetSwitch (NoWarn WarnGeneratedNameMismatch) -> o {warnGeneratedNameMismatch = False}
  SetSwitch (NoWarn WarnMetadataOperator) -> o {warnMetadataOperator = False}
  SetSwitch ResolveAll -> o {resolveAll = True}

-- | Whether a warning with no GHC flag is on.
warningOn :: Options -> WarningOption -> Bool
warningOn o w = case w of
  WarnGeneratedNameMismatch -> o.warnGeneratedNameMismatch
  WarnMetadataOperator -> o.warnMetadataOperator

-- | The value of a limit.
limitValue :: Options -> LimitOption -> Int
limitValue o l = case l of
  MaxDepth -> o.maxDepth
  MaxExpansions -> o.maxExpansions
  MaxNodes -> o.maxNodes

-- | The name of a limit, like @max-depth@.
limitName :: LimitOption -> String
limitName l = case l of
  MaxDepth -> "max-depth"
  MaxExpansions -> "max-expansions"
  MaxNodes -> "max-nodes"

-- | The name of a switch, like @dump-expansions@.
switchName :: SwitchOption -> String
switchName s = case s of
  DumpExpansions -> "dump-expansions"
  NoWarn WarnGeneratedNameMismatch -> "no-warn-generated-name-mismatch"
  NoWarn WarnMetadataOperator -> "no-warn-metadata-operator"
  ResolveAll -> "resolve-all"

-- | The switches users see. See Note [Plugin options].
userSwitches :: [SwitchOption]
userSwitches = DumpExpansions : map NoWarn [minBound ..]

allSwitches :: [SwitchOption]
allSwitches = userSwitches ++ [ResolveAll]

-- | The names of the options users see: limits first, then switches.
optionNames :: [String]
optionNames = map limitName [minBound ..] ++ map switchName userSwitches
