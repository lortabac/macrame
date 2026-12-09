-- | Unit tests of the runner itself, and of the plugin injection.
module Spec.Unit
  ( -- * Types
    Test (..),
    Verdict (..),

    -- * Tests
    tests,
  )
where

import Data.List (isInfixOf, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Driver.Plugins (Plugin)
import Macrame (plugin)
import Macrame.Internal.Diagnostic
  ( Control (..),
    Diagnostic (..),
    Level (..),
    LocalBinder (..),
    UnusedMacroLocal (..),
    level,
  )
import Macrame.Internal.Options
  ( BadNumber (..),
    LimitOption (..),
    MissingValue (..),
    OptionError (..),
    Options (..),
    SwitchOption (..),
    UnexpectedValue (..),
    UnknownOption (..),
    WarningOption (..),
    defaultOptions,
    parseOptions,
  )
import Macrame.Internal.Report (wanted)
import Spec.Diff (DiffLine (..), diff)
import Spec.Fixture (Fixture (..), loadFixture)
import Spec.Golden (Outcome (..), judge)
import Spec.Samples (nameOf, samples, warningPlugin)
import Spec.Session (Captured (..), Toolchain (..), compileWith, showSessionError)
import System.Directory (removePathForcibly)
import System.FilePath ((</>))

-- | The result of a test.
data Verdict
  = Passed
  | -- | What went wrong.
    FailedWith String

-- | A named check.
data Test = Test
  { name :: String,
    run :: IO Verdict
  }

-- | All unit tests.
tests ::
  Toolchain ->
  -- | Fixture root.
  FilePath ->
  -- | A fresh directory the tests can build in.
  FilePath ->
  [Test]
tests tc root buildRoot =
  [ pureTest "diff: equal" $
      diff ["a", "b"] ["a", "b"] == [Same "a", Same "b"],
    pureTest "diff: added line" $
      diff ["a"] ["a", "b"] == [Same "a", Added "b"],
    pureTest "diff: changed line" $
      diff ["a", "b", "c"] ["a", "x", "c"]
        == [Same "a", Removed "b", Added "x", Same "c"],
    pureTest "judge: wrong golden" $ case judge ["a"] ["b"] of
      Mismatch d -> Removed "a" `elem` d && Added "b" `elem` d
      _ -> False,
    pureTest "judge: equal golden" $ case judge ["a"] ["a"] of
      Pass -> True
      _ -> False,
    Test "static plugin runs once per module" $
      withFixture plugin "smoke/empty" "static-plugin" [] $ \f c ->
        if c.parsedModules == length f.modules
          then Passed
          else
            FailedWith
              ( "parsedResultAction ran "
                  ++ show c.parsedModules
                  ++ " times for "
                  ++ show (length f.modules)
                  ++ " modules"
              ),
    Test "plugin options reach the plugin" $
      withFixture plugin "smoke/empty" "plugin-options" [option depth] $
        \_ c ->
          if c.pluginOptions == [depth]
            then Passed
            else FailedWith ("plugin got " ++ show c.pluginOptions),
    Test "plugin runs after a recorded parse error" $
      withFixture plugin "smoke/recorded-parse-error" "recorded-parse-error" [] $
        \_ c -> calls 1 c,
    Test "plugin doesn't run after a failed parse" $
      withFixture plugin "smoke/parse-error" "parse-error" [] $
        \_ c -> calls 0 c,
    Test "warnings alone stay warnings" $
      withFixture warningPlugin "smoke/empty" "warning-only" [] $ \_ c ->
        -- GHC puts the message on the header line only if both fit in
        -- its ribbon (about 66 characters), so check the parts apart.
        let ok m =
              "warning: [-Wunused-matches]" `isInfixOf` m
                && "[Macrame] The head variable" `isInfixOf` m
         in case c.diagnostics of
              [m] | ok m -> Passed
              ds -> FailedWith ("got " ++ show ds)
  ]
    ++ optionTests
    ++ diagnosticTests
  where
    pureTest n ok = Test n (pure (if ok then Passed else FailedWith "failed"))
    calls n c
      | c.parsedModules == n = Passed
      | otherwise =
          FailedWith ("parsedResultAction ran " ++ show c.parsedModules ++ " times")
    depth = "max-depth=7"
    option o = "-fplugin-opt=Macrame:" ++ o
    -- Compile a fixture with a plugin and extra flags, and look at the result.
    withFixture ::
      Plugin ->
      -- \| Fixture name.
      String ->
      -- \| Build subdirectory.
      String ->
      -- \| Extra flags.
      [String] ->
      (Fixture -> Captured -> Verdict) ->
      IO Verdict
    withFixture p fixture sub extra k = do
      f <- loadFixture tc.ghcMajor root fixture
      let buildDir = buildRoot </> sub
      r <- compileWith p tc f.dir buildDir (f.flags ++ extra) f.modules
      removePathForcibly buildDir
      pure $ case r of
        Left e -> FailedWith ("session failed: " ++ showSessionError e)
        Right c -> k f c

-- | Tests of the option parser.
optionTests :: [Test]
optionTests =
  [ check "options: none" [] (Right defaultOptions),
    check "options: each sets its field" all' (Right set),
    check
      "options: the last value wins"
      ["max-depth=7", "max-depth=9"]
      (Right defaultOptions {maxDepth = 9}),
    check
      "options: largest value"
      ["max-nodes=" ++ show (maxBound :: Int)]
      (Right defaultOptions {maxNodes = maxBound}),
    check
      "options: above the largest value"
      ["max-nodes=" ++ big]
      (Left (tooLarge :| [])),
    check
      "options: bad numbers"
      (map ("max-depth=" ++) (NonEmpty.toList badNumbers))
      (Left notNumbers),
    check
      "options: no value"
      ["max-depth"]
      (Left (MissingValue (MkMissingValue MaxDepth) :| [])),
    check
      "options: value on a switch"
      ["dump-expansions=yes"]
      (Left (UnexpectedValue (MkUnexpectedValue DumpExpansions "yes") :| [])),
    check
      "options: empty value on a switch"
      ["dump-expansions="]
      (Left (UnexpectedValue (MkUnexpectedValue DumpExpansions "") :| [])),
    check "options: unknown" ["foo"] (Left (unknown "foo" :| [])),
    check "options: unknown, with a value" ["foo=1"] (Left (unknown "foo" :| [])),
    check "options: empty" [""] (Left (unknown "" :| [])),
    check
      "options: all errors, in order"
      ["foo", "max-depth=7", "max-nodes", "bar"]
      (Left (unknown "foo" :| [MissingValue (MkMissingValue MaxNodes), unknown "bar"]))
  ]
  where
    check n args expected =
      Test n . pure $
        let got = parseOptions args
         in if got == expected then Passed else FailedWith ("got " ++ show got)
    all' =
      [ "max-depth=1",
        "max-expansions=2",
        "max-nodes=3",
        "dump-expansions",
        "no-warn-generated-name-mismatch",
        "no-warn-metadata-operator"
      ]
    set =
      Options
        { maxDepth = 1,
          maxExpansions = 2,
          maxNodes = 3,
          dumpExpansions = True,
          warnGeneratedNameMismatch = False,
          warnMetadataOperator = False
        }
    big = show (toInteger (maxBound :: Int) + 1)
    tooLarge = TooLarge BadNumber {limit = MaxNodes, value = big}
    badNumbers = "0" :| ["abc", "-5", "+5", "1_000", ""]
    notNumbers =
      fmap (\v -> NotAPositiveNumber BadNumber {limit = MaxDepth, value = v}) badNumbers
    unknown o = UnknownOption MkUnknownOption {option = o}

-- | Tests of the diagnostic types, on the samples.
diagnosticTests :: [Test]
diagnosticTests =
  [ Test "diagnostics: a sample for every constructor" . pure $
      let got = sort (nub (map nameOf samples))
       in if got == sort allNames
            then Passed
            else FailedWith ("sample names differ: " ++ show got),
    Test "diagnostics: levels" . pure $
      case [nameOf s | s <- samples, describe (level s) /= expectedLevel s] of
        [] -> Passed
        bad -> FailedWith ("wrong level for " ++ show bad),
    Test "diagnostics: both kinds of local binder are sampled" . pure $
      let binders = [p.binder | UnusedMacroLocal p <- samples]
          isLet b = case b of
            LetBinder -> True
            PatternBinder -> False
       in if any isLet binders && not (all isLet binders)
            then Passed
            else FailedWith "missing sample",
    noWarn "diagnostics: no-warn-generated-name-mismatch" WarnGeneratedNameMismatch,
    noWarn "diagnostics: no-warn-metadata-operator" WarnMetadataOperator,
    Test "diagnostics: default options drop nothing" . pure $
      if all (wanted defaultOptions) samples then Passed else FailedWith "dropped"
  ]
  where
    noWarn n w =
      Test n . pure $
        let d = defaultOptions
            opts = case w of
              WarnGeneratedNameMismatch -> d {warnGeneratedNameMismatch = False}
              WarnMetadataOperator -> d {warnMetadataOperator = False}
            dropped = [nameOf s | s <- samples, not (wanted opts s)]
            mine s = describe (level s) == "option " ++ show w
         in if all (\s -> wanted opts s /= mine s) samples && not (null dropped)
              then Passed
              else FailedWith ("dropped " ++ show dropped)

-- | A level as text, since 'Level' has no 'Eq'.
describe :: Level -> String
describe l = case l of
  Error -> "error"
  Warning (ByFlag f) -> "flag " ++ show f
  Warning (ByOption w) -> "option " ++ show w

expectedLevel :: Diagnostic -> String
expectedLevel d = case d of
  IncompleteMacroClauses _ -> "flag Opt_WarnIncompletePatterns"
  UnusedMacroParameter _ -> "flag Opt_WarnUnusedMatches"
  UnusedMacroLocal p -> case p.binder of
    PatternBinder -> "flag Opt_WarnUnusedMatches"
    LetBinder -> "flag Opt_WarnUnusedLocalBinds"
  GeneratedNameMismatch _ -> "option WarnGeneratedNameMismatch"
  MetadataOperatorInScope _ -> "option WarnMetadataOperator"
  MalformedMacroHead _ -> "error"
  MalformedMacroBody _ -> "error"
  MacroArityMismatch _ -> "error"
  MixedMacroKinds _ -> "error"
  DiscontiguousMacroClauses _ -> "error"
  MissingMacroSignature _ -> "error"
  MalformedSignature _ -> "error"
  MalformedNameBinding _ -> "error"
  MalformedEach _ -> "error"
  MalformedSpread _ -> "error"
  ReservedName _ -> "error"
  MalformedMetadata _ -> "error"
  MalformedShape _ -> "error"
  QuotationInMacro _ -> "error"
  MalformedExpand _ -> "error"
  UnknownMacro _ -> "error"
  AmbiguousMacro _ -> "error"
  WrongNumberOfArguments _ -> "error"
  SortMismatch _ -> "error"
  AmbiguousSort _ -> "error"
  UnknownTag _ -> "error"
  AmbiguousTag _ -> "error"
  ResolutionMismatch _ -> "error"
  NoMatchingMacroClause _ -> "error"
  ArgumentNotAName _ -> "error"
  NamePrefixMismatch _ -> "error"
  MalformedMacroName _ -> "error"
  AmbiguousName _ -> "error"
  MacroNameCaptured _ -> "error"
  MacroCycle _ -> "error"
  MacroExpansionTooDeep _ -> "error"
  MacroExpansionTooLarge _ -> "error"
  BadPluginOption _ -> "error"

-- | The constructor names of 'Diagnostic'.
--
-- This list and the samples are kept by hand. -Wincomplete-patterns on
-- 'nameOf' catches a new constructor, but not a new reason: a change
-- that adds a reason must add a sample for it too.
allNames :: [String]
allNames =
  [ "MalformedMacroHead",
    "MalformedMacroBody",
    "MacroArityMismatch",
    "MixedMacroKinds",
    "DiscontiguousMacroClauses",
    "MissingMacroSignature",
    "MalformedSignature",
    "MalformedNameBinding",
    "MalformedEach",
    "MalformedSpread",
    "ReservedName",
    "MalformedMetadata",
    "MalformedShape",
    "QuotationInMacro",
    "MalformedExpand",
    "UnknownMacro",
    "AmbiguousMacro",
    "WrongNumberOfArguments",
    "SortMismatch",
    "AmbiguousSort",
    "UnknownTag",
    "AmbiguousTag",
    "ResolutionMismatch",
    "NoMatchingMacroClause",
    "ArgumentNotAName",
    "NamePrefixMismatch",
    "MalformedMacroName",
    "AmbiguousName",
    "MacroNameCaptured",
    "MacroCycle",
    "MacroExpansionTooDeep",
    "MacroExpansionTooLarge",
    "IncompleteMacroClauses",
    "UnusedMacroParameter",
    "UnusedMacroLocal",
    "GeneratedNameMismatch",
    "MetadataOperatorInScope",
    "BadPluginOption"
  ]
