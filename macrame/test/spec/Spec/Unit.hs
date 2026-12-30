-- | Unit tests of the runner itself, and of the plugin injection.
module Spec.Unit
  ( -- * Types
    Test (..),
    Verdict (..),

    -- * Tests
    tests,
  )
where

import Control.Exception (evaluate)
import Data.Functor.Identity (runIdentity)
import Data.IORef (newIORef, readIORef)
import Data.List (isInfixOf, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..), fsLit, unpackFS)
import GHC.Driver.Plugins (Plugin)
import GHC.Hs
  ( GhcPs,
    HsDecl (..),
    HsModule (..),
    ImportDecl (..),
    Sig (..),
  )
import GHC.Parser.Annotation (LocatedN, noLocA)
import GHC.Types.Name.Occurrence
  ( OccName,
    mkDataOcc,
    mkRecFieldOccFS,
    mkTcOcc,
    mkTyVarOcc,
    mkVarOcc,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrQual, mkRdrUnqual, rdrNameOcc)
import GHC.Types.SrcLoc
  ( GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    mkRealSrcLoc,
    mkRealSrcSpan,
    mkSrcLoc,
    mkSrcSpan,
    noSrcSpan,
    realSrcSpanStart,
    srcLocLine,
    unLoc,
  )
import GHC.Unit.Module
  ( Module,
    mkModule,
    mkModuleName,
    moduleName,
    moduleNameString,
    stringToUnit,
  )
import GHC.Utils.Outputable (SDoc, defaultSDocContext, showSDocOneLine)
import GHC.Utils.Outputable qualified as Outputable
import Macrame (plugin)
import Macrame.Internal.Declared
  ( Constructor (..),
    DataDecl (..),
    Declared (DataType, NotAType, SourceOnly, Synonym, Unavailable),
    Form (..),
    Head (..),
    Lookup (..),
    Parameters (..),
    SynonymDecl (..),
    Written (..),
    fromSigType,
  )
import Macrame.Internal.Diagnostic
  ( Control (..),
    Diagnostic (..),
    Global (..),
    Level (..),
    LocalBinder (..),
    MalformedShape (..),
    MalformedSignature (..),
    ResolutionProblem (..),
    ShapeProblem (..),
    Shown (..),
    SignatureProblem (..),
    SortMismatch (..),
    SortProblem (DeclsNotAResult),
    Unseen (..),
    UnusedMacroLocal (..),
    level,
  )
import Macrame.Internal.Load (forgetAll)
import Macrame.Internal.Options
  ( BadNumber (..),
    LimitOption (..),
    MissingValue (..),
    OptionError (MissingValue, NotAPositiveNumber, UnexpectedValue, UnknownOption),
    Options (..),
    SwitchOption (..),
    UnexpectedValue (..),
    UnknownOption (..),
    WarningOption (..),
    defaultOptions,
    parseOptions,
  )
import Macrame.Internal.Options qualified as Options
import Macrame.Internal.Report (wanted)
import Macrame.Internal.Resolve
  ( Answers (..),
    Fallback (..),
    GeneratedSplices (..),
    Judged (..),
    Resolved (..),
    Segment (..),
    Split (..),
    classify,
    generatedSplices,
    judgeNames,
    lastGroup,
    nextGroup,
    resolveAt,
    seenAt,
    segmentOf,
    segments,
    startGroups,
    suspends,
  )
import Macrame.Internal.Scope
  ( Avail (..),
    Bundle (..),
    Children (..),
    Entity (..),
    Exports (..),
    ImportList (..),
    ImportSpec (..),
    Item (..),
    ListMode (..),
    Resolution (..),
    Scope,
    definitions,
    entities,
    resolve,
    scope,
    staged,
    withImplicitPrelude,
  )
import Macrame.Internal.Signature
  ( BlockReason (..),
    Blocker (..),
    Known (..),
    emptyKnown,
    gatherWith,
    localDeclared,
    markCycles,
    recorded,
    sources,
    verdictOf,
  )
import Macrame.Internal.Signature qualified as Signature
import Macrame.Internal.Sort
  ( Fixed (..),
    Leaf (..),
    MacroSort (..),
    Match (..),
    Result (..),
    Sort (..),
    SortVariable (..),
    freshListSort,
    macroVariables,
    matchResult,
    matchSort,
    pprMacroSort,
    pprResult,
    pprSort,
    substitute,
  )
import Macrame.Internal.Stub (sortsModule, stub)
import Spec.Body (bodyTests)
import Spec.Capture (captureTests)
import Spec.Check (checkTests)
import Spec.Coverage (coverageTests)
import Spec.Describe (describeTests)
import Spec.Diff (DiffLine (..), diff, render)
import Spec.Expand (expandTests)
import Spec.Fixture (Fixture (..), loadFixture)
import Spec.Golden (Outcome (..), judge)
import Spec.Hygiene (hygieneTests)
import Spec.Match (matchTests)
import Spec.Names (namesTests)
import Spec.NoCode (noCodeTests)
import Spec.Parse (parseModuleText)
import Spec.Pattern (patternTests)
import Spec.Plugins
  ( Agree (..),
    Agreement (..),
    agreePlugin,
    heldPlugin,
    noAgree,
    termsPlugin,
  )
import Spec.References (referenceTests)
import Spec.Regroup (regroupTests)
import Spec.Samples (nameOf, samples, warningPlugin)
import Spec.Session (Captured (..), Toolchain (..), compileWith, showSessionError)
import Spec.SpreadPattern (spreadPatternTests)
import Spec.Suspend (suspendTests)
import Spec.Table (recompileTests, tableTests)
import Spec.Term (termTests)
import Spec.Test (Test (..), Verdict (..))
import System.Directory (removePathForcibly)
import System.FilePath ((</>))
import System.Timeout (timeout)

-- | All unit tests. Each starts with no table cached or kept, as in a
-- new process.
tests ::
  Toolchain ->
  -- | Fixture root.
  FilePath ->
  -- | A fresh directory the tests can build in.
  FilePath ->
  [Test]
tests tc root buildRoot = map fresh (unitTests tc root buildRoot)
  where
    fresh t = t {run = forgetAll >> t.run}

-- | The unit tests, as written.
unitTests :: Toolchain -> FilePath -> FilePath -> [Test]
unitTests tc root buildRoot =
  [ pureTest "diff: equal" $
      diff ["a", "b"] ["a", "b"] == [Same "a", Same "b"],
    pureTest "diff: added line" $
      diff ["a"] ["a", "b"] == [Same "a", Added "b"],
    pureTest "diff: changed line" $
      diff ["a", "b", "c"] ["a", "x", "c"]
        == [Same "a", Removed "b", Added "x", Same "c"],
    pureTest "diff: long equal prefix and suffix" $
      let ls = map show [1 :: Int .. 50]
          old = ls ++ ["a", "b", "c"] ++ ls
          new = ls ++ ["a", "x", "c"] ++ ls
       in diff old new
            == map Same (ls ++ ["a"]) ++ [Removed "b", Added "x"] ++ map Same ("c" : ls),
    pureTest "diff: lines only added at the end" $
      diff ["a", "b"] ["a", "b", "c", "d"] == [Same "a", Same "b", Added "c", Added "d"],
    pureTest "diff: render shows the change with context" $
      let ls = map show [1 :: Int .. 30]
       in render (diff ls (take 15 ls ++ ["new"] ++ drop 15 ls))
            == ["  ..."]
              ++ map ("  " ++) ["13", "14", "15"]
              ++ ["+ new"]
              ++ map ("  " ++) ["16", "17", "18"]
              ++ ["  ..."],
    pureTest "diff: render shows every line near a change" $
      render (diff ["a", "b"] ["a", "c"]) == ["  a", "- b", "+ c"],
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
    ++ importTests
    ++ resolveTests
    ++ syntaxTests tc
    ++ sortTests
    ++ variableTests
    ++ readerTests tc
    ++ recordedTests tc
    ++ judgeTests
    ++ performanceTests tc
    ++ termTests tc
    ++ patternTests tc
    ++ spreadPatternTests tc
    ++ matchTests tc
    ++ coverageTests tc
    ++ bodyTests tc
    ++ checkTests tc
    ++ suspendTests tc
    ++ expandTests tc
    ++ referenceTests tc
    ++ captureTests
    ++ hygieneTests tc
    ++ describeTests tc
    ++ namesTests tc
    ++ regroupTests tc
    ++ tableTests tc
    ++ recompileTests tc root buildRoot
    ++ noCodeTests tc root buildRoot
    ++ [agreement, termsRead, heldUses]
  where
    -- Both uses have a tag whose shape names a type not in scope.
    heldUses = Test "uses: a use whose check is blocked is held" $ do
      ref <- newIORef []
      v <- withFixture (heldPlugin ref) "suspend/held-tag-in-use" "held-uses" [] $ \_ _ ->
        Passed
      got <- readIORef ref
      pure $ case v of
        Passed
          | got == ["13:5", "16:6"] -> Passed
          | otherwise -> FailedWith ("got " ++ show got)
        failed -> failed
    termsRead = Test "terms: the plugin reads uses" $ do
      ref <- newIORef []
      v <- withFixture (termsPlugin ref) "terms/read" "terms-read" [] $ \_ c ->
        case filter ("[Macrame]" `isInfixOf`) c.diagnostics of
          [] -> Passed
          ds -> FailedWith (unlines ds)
      got <- readIORef ref
      pure $ case v of
        Passed
          | got == expectedTerms -> Passed
          | otherwise -> FailedWith ("got\n" ++ unlines got)
        failed -> failed
    agreement = Test "agreement: sorts from syntax equal sorts from interfaces" $ do
      ref <- newIORef noAgree
      v <- withFixture (agreePlugin ref) "sorts/agree" "agree" [] $ \_ c ->
        if null c.diagnostics then Passed else FailedWith (unlines c.diagnostics)
      a <- readIORef ref
      pure $ case v of
        Passed -> agreed a.agreements
        failed -> failed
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
        "no-warn-metadata-operator",
        "resolve-all"
      ]
    set =
      Options
        { maxDepth = 1,
          maxExpansions = 2,
          maxNodes = 3,
          dumpExpansions = True,
          warnGeneratedNameMismatch = False,
          warnMetadataOperator = False,
          resolveAll = True
        }
    big = show (toInteger (maxBound :: Int) + 1)
    tooLarge = Options.TooLarge BadNumber {limit = MaxNodes, value = big}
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
  FreshNameScope _ -> "error"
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
  UnknownType _ -> "error"
  AmbiguousType _ -> "error"
  NotLocalType _ -> "error"
  UnsupportedDeclaration _ -> "error"
  NoMatchingMacroClause _ -> "error"
  ArgumentNotAName _ -> "error"
  NamePrefixMismatch _ -> "error"
  MalformedMacroName _ -> "error"
  AmbiguousName _ -> "error"
  MacroNameCaptured _ -> "error"
  MacroCycle _ -> "error"
  MacroExpansionTooDeep _ -> "error"
  MacroExpansionTooLarge _ -> "error"
  SuspendedUseCompiled _ -> "error"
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
    "FreshNameScope",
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
    "UnknownType",
    "AmbiguousType",
    "NotLocalType",
    "UnsupportedDeclaration",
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
    "SuspendedUseCompiled",
    "BadPluginOption"
  ]

-- Scope tests

-- | Tests of import lists, on hand-built imports.
importTests :: [Test]
importTests =
  [ finds "imports: no list" [spec "A" True Nothing] $
      [(var "x", [ax]), (qvar "A" "x", [ax])],
    finds "imports: as" [(spec "A" True Nothing) {qualifier = mkModuleName "B"}] $
      [(var "x", [ax]), (qvar "B" "x", [ax]), (qvar "A" "x", [])],
    finds "imports: qualified" [spec "A" False Nothing] $
      [(var "x", []), (qvar "A" "x", [ax])],
    finds "imports: qualified as" [(spec "A" False Nothing) {qualifier = q}] $
      [(qvar "Q" "x", [ax]), (qvar "A" "x", [])],
    finds "imports: a value" [only [item (mkVarOcc "x") NoChildren]] $
      [(var "x", [ax]), (con "C", []), (tyCon "T", [])],
    finds "imports: a type alone" [only [item (mkTcOcc "T") NoChildren]] $
      [(tyCon "T", [aT]), (con "C", []), (var "f", [])],
    finds "imports: an associated type alone" [only [item (mkTcOcc "F") NoChildren]] $
      [(tyCon "F", [aF]), (tyCon "K", []), (var "m", [])],
    finds "imports: an associated type with (..)" [only [assoc AllChildren]] $
      [(tyCon "F", [aF]), (tyCon "K", []), (var "m", [])],
    finds
      "imports: an associated type with a sibling"
      [only [item (mkTcOcc "F") (SomeChildren [mkVarOcc "m"])]]
      [(tyCon "F", [aF]), (tyCon "K", []), (var "m", [am])],
    finds "imports: T(..)" [only [item (mkTcOcc "T") AllChildren]] $
      [(tyCon "T", [aT]), (con "C", [aC]), (con "D", [aD]), (var "f", [af])],
    finds
      "imports: T(C, f)"
      [only [item (mkTcOcc "T") (SomeChildren [mkDataOcc "C", mkVarOcc "f"])]]
      [(tyCon "T", [aT]), (con "C", [aC]), (con "D", []), (var "f", [af])],
    finds "imports: pattern P" [only [item (mkDataOcc "P") NoChildren]] $
      [(con "P", [aP]), (tyCon "P", [])],
    finds "imports: type (+)" [only [item (mkTcOcc "+") NoChildren]] $
      [(tyCon "+", [aPlus]), (var "+", [])],
    finds
      "imports: a bare field item gives every field"
      [ (spec "R" True (Just (ImportList Only [item (mkVarOcc "f") NoChildren])))
          { exports = Just (Exports records)
          }
      ]
      [(var "f", [r1f, r2f]), (tyCon "R1", [])],
    finds "hiding: a plain C hides the constructor and the type" [hiding [plain "C"]] $
      [(con "C", []), (tyCon "C", []), (con "D", [aD]), (tyCon "T", [aT])],
    finds "hiding: a plain (:+) hides both operators" [hiding [plain ":+"]] $
      [(con ":+", []), (tyCon ":+", []), (var "x", [ax])],
    finds "hiding: type X hides the constructor too" [hiding [plain "X"]] $
      [(con "X", []), (tyCon "X", []), (var "x", [ax])],
    finds "hiding: pattern P hides only the constructor" [hiding [pat "P"]] $
      [(con "P", []), (tyCon "P", [aPT])],
    finds "hiding: f hides the value and the field" [hiding [value "f"]] $
      [(var "f", []), (var "x", [ax])],
    finds "hiding: T(..)" [hiding [item (mkTcOcc "T") AllChildren]] $
      [(tyCon "T", []), (con "C", []), (var "f", [afv]), (var "x", [ax])],
    finds
      "merging: one entity imported twice is one"
      [spec "A" True Nothing, specOf "Re" [Single ax]]
      [(var "x", [ax])],
    Test "merging: two entities are ambiguous, in a stable order" . pure $
      let s = importScope [specOf "B" [Single bx], specOf "A" [Single ax]]
       in case resolve s (var "x") of
            Ambiguous e (e' :| []) | e == ax && e' == bx -> Passed
            r -> FailedWith ("got " ++ showEntities (entities r)),
    finds
      "merging: two imports under one qualifier"
      [ (specOf "A" [Single ax]) {qualifier = mkModuleName "Q"},
        (specOf "B" [Single bx, Single by]) {qualifier = mkModuleName "Q"}
      ]
      [(qvar "Q" "x", [ax, bx]), (qvar "Q" "y", [by])],
    finds
      "imports: T(..) skips a lone field whose parent is spelled T"
      [specOf "A" [bundle aT [aT, aC], bundle bT [bfoo]] `withItems` [tAll]]
      [(tyCon "T", [aT]), (con "C", [aC]), (var "foo", [])]
  ]
  where
    -- Resolve each name in the scope of the imports, and compare.
    finds n is cases = Test n . pure $
      case [ (r, got)
           | (r, want) <- cases,
             let got = entities (resolve (importScope is) r),
             Set.fromList got /= Set.fromList want
           ] of
        [] -> Passed
        bad ->
          FailedWith (unwords [showRdr r ++ " gave " ++ showEntities g | (r, g) <- bad])
    only xs = spec "A" True (Just (ImportList Only xs))
    hiding xs = spec "A" True (Just (ImportList Hiding xs))
    plain o = item (mkTcOcc o) NoChildren
    item o c = Item {name = o, children = c}
    q = mkModuleName "Q"
    pat o = item (mkDataOcc o) NoChildren
    value o = item (mkVarOcc o) NoChildren
    tAll = item (mkTcOcc "T") AllChildren
    assoc = item (mkTcOcc "F")
    withItems i xs = i {items = Just (ImportList Only xs)}
    -- A type T of module B, not exported, and a lone field of it.
    bT = Entity modB (mkTcOcc "T")
    bfoo = Entity modB (mkRecFieldOccFS (fsLit "MkT") (fsLit "foo"))

-- | Tests of lookups and of the comparison with GHC.
resolveTests :: [Test]
resolveTests =
  [ Test "resolve: an original name is itself" . pure $
      let z = Entity modA (mkVarOcc "z")
       in expect (entities (resolve mempty (Orig z.home z.occ))) [z],
    Test "classify: the same entities" . pure $
      case classify unseen [ax, bx] [bx, ax] of
        Nothing -> Passed
        Just _ -> FailedWith "a difference",
    Test "classify: an unseen definition" . pure $
      case classify unseen [] [ax] of
        Just (UnseenDefinition NotGenerated) -> Passed
        _ -> FailedWith "wrong reason",
    Test "classify: a generated definition" . pure $
      case classify (const (GeneratedAt noSrcSpan)) [] [ax] of
        Just (UnseenDefinition (GeneratedAt _)) -> Passed
        _ -> FailedWith "wrong reason",
    Test "classify: unseen candidates" . pure $
      case (classify unseen [ax] [ax, bx], classify unseen [] [ax, bx]) of
        (Just (UnseenCandidates _), Just (UnseenCandidates _)) -> Passed
        _ -> FailedWith "wrong reason",
    Test "classify: a disagreement" . pure $
      case ( classify unseen [ax] [bx],
             classify unseen [ax] [],
             classify unseen [ax, by] [ax, bx]
           ) of
        (Just (Disagreement _), Just (Disagreement _), Just (Disagreement _)) -> Passed
        _ -> FailedWith "wrong reason",
    Test "resolve: a type variable never resolves" . pure $
      expect (entities (resolve (importScope [spec "A" True Nothing]) tyVar)) [],
    pureTest "suspends: not in scope" $ suspends (named NotInScope Nothing),
    pureTest "suspends: ambiguous" $ suspends (named (Ambiguous aT (aC :| [])) Nothing),
    pureTest "suspends: not when found" $ not (suspends (named (Found aT) Nothing)),
    pureTest "suspends: not when the fallback is found" $
      not (suspends (named NotInScope (Just (fallback (Found aC))))),
    pureTest "suspends: the fallback is not in scope" $
      suspends (named NotInScope (Just (fallback NotInScope))),
    pureTest "suspends: the fallback is ambiguous" $
      suspends (named NotInScope (Just (fallback (Ambiguous aC (aD :| []))))),
    -- Cuts at lines 10 and 20.
    pureTest "seenAt: the names of the splice's group and earlier ones" $
      lineOf (seenAt cuts (place 15 1) [nameAt 5 1, nameAt 12 1, nameAt 25 1]) == [5, 12],
    pureTest "seenAt: all names when none is seen" $
      lineOf (seenAt cuts (place 5 1) [nameAt 25 1]) == [25],
    pureTest "seenAt: a name inside a cut is before it" $
      lineOf (seenAt cuts (place 8 1) [nameAt 10 5, nameAt 12 1]) == [10]
  ]
  where
    unseen = const NotGenerated
    pureTest n ok = Test n (pure (if ok then Passed else FailedWith "failed"))
    named found fb = namedAt noSrcSpan found fb
    namedAt at found fb =
      MkResolved
        { name = mkRdrUnqual (mkTcOcc "T"),
          at,
          segment = Segment 1,
          found,
          fallback = fb
        }
    fallback found = Fallback {name = mkRdrUnqual (mkDataOcc "T"), found}
    loc l c = mkRealSrcLoc (fsLit "Test.hs") l c
    cut :: Int -> RealSrcSpan
    cut l = mkRealSrcSpan (loc l 1) (loc l 20)
    cuts = [cut 10, cut 20]
    place :: Int -> Int -> SrcSpan
    place l c = let p = mkSrcLoc (fsLit "Test.hs") l c in mkSrcSpan p p
    nameAt l c = namedAt (place l c) NotInScope Nothing
    lineOf rs = [srcLocLine (realSrcSpanStart s) | r <- rs, RealSrcSpan s _ <- [r.at]]
    tyVar = mkRdrUnqual (mkTyVarOcc "a")
    expect got want
      | got == want = Passed
      | otherwise = FailedWith ("got " ++ showEntities got)

-- | Hand-built imports: module A exports these.
exportsA :: [Avail]
exportsA =
  [ Single ax,
    bundle aT [aT, aC, aD, af],
    bundle aK [aK, am, aF],
    Single aP,
    bundle aPT [aPT],
    bundle aPlus [aPlus],
    bundle aPair [aPair, aPairCon],
    bundle aX [aX, aXCon],
    bundle aCT [aCT],
    Single afv
  ]

-- | An avail with children.
bundle :: Entity -> [Entity] -> Avail
bundle p ms = WithChildren Bundle {parent = p, members = ms}

records :: [Avail]
records = [bundle r1 [r1, r1c, r1f], bundle r2 [r2, r2c, r2f]]
  where
    r1 = Entity modR (mkTcOcc "R1")
    r1c = Entity modR (mkDataOcc "MkR1")
    r2 = Entity modR (mkTcOcc "R2")
    r2c = Entity modR (mkDataOcc "MkR2")

ax, aT, aC, aD, af, aK, am, aF, aP, aPT :: Entity
aPlus, aPair, aPairCon, aX, aXCon, aCT, afv :: Entity
ax = Entity modA (mkVarOcc "x")
aT = Entity modA (mkTcOcc "T")
aC = Entity modA (mkDataOcc "C")
aD = Entity modA (mkDataOcc "D")
af = Entity modA (mkRecFieldOccFS (fsLit "C") (fsLit "f"))
aK = Entity modA (mkTcOcc "K")
am = Entity modA (mkVarOcc "m")
aF = Entity modA (mkTcOcc "F")
aP = Entity modA (mkDataOcc "P")
aPT = Entity modA (mkTcOcc "P")

aPlus = Entity modA (mkTcOcc "+")

aPair = Entity modA (mkTcOcc ":+")

aPairCon = Entity modA (mkDataOcc ":+")

aX = Entity modA (mkTcOcc "X")

aXCon = Entity modA (mkDataOcc "X")

-- A class C, next to the constructor C of T.
aCT = Entity modA (mkTcOcc "C")

-- A value f, next to the field f.
afv = Entity modA (mkVarOcc "f")

bx, by, r1f, r2f :: Entity
bx = Entity modB (mkVarOcc "x")
by = Entity modB (mkVarOcc "y")
r1f = Entity modR (mkRecFieldOccFS (fsLit "MkR1") (fsLit "f"))
r2f = Entity modR (mkRecFieldOccFS (fsLit "MkR2") (fsLit "f"))

modA, modB, modR, modLocal :: Module
modA = pkgModule "A"
modB = pkgModule "B"
modR = pkgModule "R"
modLocal = mkModule (stringToUnit "main") (mkModuleName "Local")

pkgModule :: String -> Module
pkgModule = mkModule (stringToUnit "pkg") . mkModuleName

-- | An import of a module with the exports of A.
spec :: String -> Bool -> Maybe ImportList -> ImportSpec
spec m unq is =
  ImportSpec
    { qualifier = mkModuleName m,
      unqualified = unq,
      items = is,
      exports = Just (Exports exportsA),
      source = False
    }

-- | A plain import of a module with these exports.
specOf :: String -> [Avail] -> ImportSpec
specOf m as = (spec m True Nothing) {exports = Just (Exports as)}

importScope :: [ImportSpec] -> Scope
importScope = scope modLocal []

var, con, tyCon :: String -> RdrName
var = mkRdrUnqual . mkVarOcc
con = mkRdrUnqual . mkDataOcc
tyCon = mkRdrUnqual . mkTcOcc

qvar :: String -> String -> RdrName
qvar m = mkRdrQual (mkModuleName m) . mkVarOcc

showRdr :: RdrName -> String
showRdr r = case r of
  Unqual o -> occNameString o
  Qual m o -> moduleNameString m ++ "." ++ occNameString o
  _ -> "?"

showEntities :: [Entity] -> String
showEntities es =
  show [moduleNameString (moduleName e.home) ++ "." ++ occNameString e.occ | e <- es]

-- | Tests that parse a module first.
syntaxTests :: Toolchain -> [Test]
syntaxTests toolchain =
  [ parsed "definitions: every kind of declaration" definitionsText $ \m ->
      let ds = m.hsmodDecls ++ [stub (noLocA (var "answer")) noSrcSpan]
          got = Set.fromList (map (.occ) (definitions modLocal ds))
       in if got == Set.fromList expectedDefinitions
            then Passed
            else FailedWith ("got " ++ show (map occNameString (Set.toList got))),
    parsed "staged: a splice divides the scope" stagedText $ \m ->
      let scopes = staged modLocal (segments m.hsmodDecls).parts []
          sees s n = not (null (entities (resolve s (var n))))
       in case scopes of
            s1 :| [s2]
              | sees s1 "before",
                not (sees s1 "after"),
                sees s2 "before",
                sees s2 "after" ->
                  Passed
            _ -> FailedWith "wrong scopes",
    parsed "segments: one splice gives two segments" stagedText $ \m ->
      let split = segments m.hsmodDecls
          at l c = let p = mkSrcLoc (fsLit "Test.hs") l c in mkSrcSpan p p
          segmentAt l c = segmentOf split.splices (at l c)
       in if length split.parts == 2
            && segmentAt 3 1 == Segment 1
            && segmentAt 7 1 == Segment 2
            then Passed
            else FailedWith ("got " ++ show (length split.parts) ++ " segments"),
    parsed "segments: a name inside a splice is before it" stagedText $ \m ->
      let splices = (segments m.hsmodDecls).splices
          at c = let p = mkSrcLoc (fsLit "Test.hs") 5 c in mkSrcSpan p p
       in if all (\c -> segmentOf splices (at c) == Segment 1) [1, 3]
            then Passed
            else FailedWith "wrong segment",
    parsed "segments: a naked splice" nakedText $ \m ->
      let split = segments m.hsmodDecls
          loc l c = mkSrcLoc (fsLit "Test.hs") l c
          -- The splice is just the name makeThings.
          name = mkSrcSpan (loc 5 1) (loc 5 11)
          after = mkSrcSpan (loc 7 1) (loc 7 1)
       in if length split.parts == 2
            && segmentOf split.splices name == Segment 1
            && segmentOf split.splices after == Segment 2
            then Passed
            else FailedWith "wrong segment",
    parsed "segments: a line that is a use does not cut" lineText $ \m ->
      let split = segments m.hsmodDecls
       in if length split.parts == 1
            && null split.splices
            && all (\(l, c) -> segmentOf split.splices (pos l c) == Segment 1) places
            then Passed
            else FailedWith ("got " ++ show (length split.parts) ++ " segments"),
    parsed "segments: a use in $(..) cuts" spliceUseText $ \m ->
      let split = segments m.hsmodDecls
       in if length split.parts == 2 && segmentOf split.splices (pos 7 1) == Segment 2
            then Passed
            else FailedWith ("got " ++ show (length split.parts) ++ " segments"),
    parsed "segments: a name in a line is in the line's segment" lineAfterSplice $ \m ->
      let split = segments m.hsmodDecls
       in if segmentOf split.splices (pos 4 10) == Segment 2
            then Passed
            else FailedWith "wrong segment",
    parsed "generated splices: one an expansion generated" generatedText $ \m ->
      -- The second splice stands for one an expansion generated.
      let splices = take 1 (segments m.hsmodDecls).splices
          got = generatedSplices splices m.hsmodDecls
       in if got.segments == [Segment 2] then Passed else FailedWith "wrong segments",
    parsed "generated splices: the span of each one" generatedText $ \m ->
      let splices = take 1 (segments m.hsmodDecls).splices
          got = generatedSplices splices m.hsmodDecls
          lines' = map (srcLocLine . realSrcSpanStart) got.spans
       in if lines' == [5] then Passed else FailedWith ("got " ++ show lines'),
    parsed "generated splices: none" stagedText $ \m ->
      let split = segments m.hsmodDecls
          got = generatedSplices split.splices m.hsmodDecls
       in if null got.segments then Passed else FailedWith "some found",
    lastTest
      "groups: a segment with a generated splice waits for its last group"
      [1]
      [Just 1, Nothing, Just 2]
      [False, True, True],
    lastTest "groups: with no generated splice, each group is last" [] [Just 1, Just 2] $
      [True, True],
    groupsTest
      "groups: an empty group takes the next segment"
      []
      [Just 1, Nothing, Just 3]
      [1, 2, 3],
    groupsTest
      "groups: an empty first group of a segment with a generated splice"
      [2]
      [Just 1, Nothing, Nothing]
      [1, 2, 2],
    groupsTest
      "groups: an empty group after a generated splice stays on its segment"
      [1]
      [Just 1, Nothing, Just 2]
      [1, 1, 2],
    groupsTest
      "groups: each generated splice counts one group"
      [1, 1]
      [Just 1, Nothing, Nothing, Nothing]
      [1, 1, 1, 2],
    prelude "withImplicitPrelude: added when on" True dataList ["Prelude", "Data.List"],
    prelude "withImplicitPrelude: not when off" False dataList ["Data.List"],
    prelude
      "withImplicitPrelude: not with an explicit Prelude import"
      True
      "import qualified Prelude as P\nimport Data.List\n"
      ["Prelude", "Data.List"],
    prelude
      "withImplicitPrelude: not with a plain Prelude import"
      True
      "import Prelude ()\n"
      ["Prelude"],
    parsed "resolve: a local name, plain and qualified" localText $ \m ->
      let s = scope modLocal m.hsmodDecls []
          local = [Entity modLocal (mkVarOcc "x")]
       in if entities (resolve s (var "x")) == local
            && entities (resolve s (qvar "Local" "x")) == local
            then Passed
            else FailedWith "not found"
  ]
  where
    parsed n text k = Test n $ do
      r <- parseModuleText toolchain extensions text
      pure (maybe (FailedWith "does not parse") k r)
    extensions = ["TemplateHaskell", "TypeData", "PatternSynonyms", "TypeFamilies"]
    prelude n on imports want =
      parsed n ("module Local where\n" ++ imports) $ \m ->
        let got =
              [ moduleNameString (unLoc (unLoc i).ideclName)
              | i <- withImplicitPrelude on (mkModuleName "Local") m.hsmodImports
              ]
         in if got == want then Passed else FailedWith ("got " ++ show got)
    dataList = "import Data.List\n"
    localText = "module Local where\nx = 1\n"
    pos l c = let p = mkSrcLoc (fsLit "Test.hs") l c in mkSrcSpan p p
    places = [(5, 10), (7, 1)]
    -- The segments the groups compare, and whether each is the last
    -- of its segment.
    runGroups generated found =
      let start =
            startGroups
              GeneratedSplices {segments = map Segment generated, spans = []}
          step (ks, g) f =
            let (k, g') = nextGroup (Segment <$> f) g in (ks ++ [(k, lastGroup k g')], g')
       in fst (foldl step ([], start) found)
    groupsTest n generated found want =
      Test n . pure $
        let got = [k | (Segment k, _) <- runGroups generated found]
         in if got == want then Passed else FailedWith ("got " ++ show got)
    lastTest n generated found want =
      Test n . pure $
        let got = map snd (runGroups generated found)
         in if got == want then Passed else FailedWith ("got " ++ show got)

definitionsText :: String
definitionsText =
  unlines
    [ "module Local where",
      "data T = MkT {f :: Int} | MkU {g :: Int, f :: Int}",
      "class Cls a where",
      "  type Assoc a",
      "  meth :: a -> Int",
      "(p1, p2) = (1, 2)",
      "foreign import ccall \"sin\" fsin :: Double -> Double",
      "pattern Ps {pf} = Just pf",
      "data family DF a",
      "data instance DF Int = DI1 | DI2 {h :: Int}",
      "type family TF a",
      "type data K = K1",
      "type Syn = Int",
      "sig :: Int",
      "$(pure [])"
    ]

-- | What 'definitionsText' defines, plus the stub of a macro 'answer'.
-- Every field's parent is the first constructor of its declaration.
expectedDefinitions :: [OccName]
expectedDefinitions =
  [ mkTcOcc "T",
    mkDataOcc "MkT",
    mkDataOcc "MkU",
    mkRecFieldOccFS (fsLit "MkT") (fsLit "f"),
    mkRecFieldOccFS (fsLit "MkT") (fsLit "g"),
    mkTcOcc "Cls",
    mkTcOcc "Assoc",
    mkVarOcc "meth",
    mkVarOcc "p1",
    mkVarOcc "p2",
    mkVarOcc "fsin",
    mkDataOcc "Ps",
    mkRecFieldOccFS (fsLit "Ps") (fsLit "pf"),
    mkTcOcc "DF",
    mkDataOcc "DI1",
    mkDataOcc "DI2",
    mkRecFieldOccFS (fsLit "DI1") (fsLit "h"),
    mkTcOcc "TF",
    mkTcOcc "K",
    mkTcOcc "K1",
    mkTcOcc "Syn",
    mkVarOcc "answer"
  ]

nakedText :: String
nakedText =
  unlines
    [ "module Local where",
      "",
      "before = 1",
      "",
      "makeThings",
      "",
      "after = 2"
    ]

-- | A naked line that is a use, between two definitions.
lineText :: String
lineText =
  unlines
    [ "module Local where",
      "",
      "before = 1",
      "",
      "expand m before",
      "",
      "after = 2"
    ]

-- | A use in a real splice.
spliceUseText :: String
spliceUseText =
  unlines
    [ "module Local where",
      "",
      "before = 1",
      "",
      "$(expand m before)",
      "",
      "after = 2"
    ]

-- | A line after a splice.
lineAfterSplice :: String
lineAfterSplice =
  unlines
    [ "module Local where",
      "before = 1",
      "$(pure [])",
      "expand m before",
      "after = 2"
    ]

-- | A line in segment 2 of 3.
-- | Two splices: three segments.
generatedText :: String
generatedText =
  unlines
    [ "module Local where",
      "before = 1",
      "$(pure [])",
      "after = 2",
      "$(pure [])",
      "last = 3"
    ]

stagedText :: String
stagedText =
  unlines
    [ "module Local where",
      "",
      "before = 1",
      "",
      "$(pure [])",
      "",
      "after = 2"
    ]

-- Sorts

-- | Rendering of sorts.
sortTests :: [Test]
sortTests =
  [ renders "a leaf" (Leaf ExprSort) "Expr",
    renders "a nested list" (List (List (Leaf TySort))) "[[Ty]]",
    renders "a tuple" (Tuple (Leaf ExprSort) (Leaf TySort) []) "(Expr, Ty)",
    renders "unit" Unit "()",
    renders "an annotated sort" (Annotated var' ty') "Var ::: Ty",
    renders
      "nested on the left"
      (Annotated (Annotated var' ty') ty')
      "(Var ::: Ty) ::: Ty",
    renders "a macro with no parameters" (macroOf [] (Returns expr')) "Macro Expr",
    renders "a list result" (macroOf [] (Returns (List expr'))) "Macro [Expr]",
    renders
      "an annotated result"
      (macroOf [] (Returns (Annotated var' ty')))
      "Macro (Var ::: Ty)",
    renders
      "two parameters"
      (macroOf [expr', ty'] (Returns expr'))
      "Macro (Expr -> Ty -> Expr)",
    renders "a Decls result" (macroOf [var'] ReturnsDecls) "Macro (Var -> Decls)",
    renders
      "nested macros"
      (macroOf [macroOf [expr'] ReturnsDecls] ReturnsDecls)
      "Macro (Macro (Expr -> Decls) -> Decls)",
    renders "a shape" (Shape (Entity modA (mkTcOcc "RecordDesc"))) "RecordDesc",
    renders
      "sort variables"
      (macroOf [a, macroOf [a] (Returns b)] (Returns b))
      "Macro (a -> Macro (a -> b) -> b)",
    renders "a fresh list" freshListSort "[Local]"
  ]
  where
    renders n x want =
      Test ("sort: " ++ n) . pure $
        let got = oneLine (pprSort x)
         in if got == want then Passed else FailedWith ("got " ++ got)
    macroOf ps r = Macro MacroSort {parameters = ps, result = r}
    expr' = Leaf ExprSort
    ty' = Leaf TySort
    var' = Leaf VarSort
    a = Variable (SortVariable (LexicalFastString (fsLit "a")))
    b = Variable (SortVariable (LexicalFastString (fsLit "b")))

oneLine :: SDoc -> String
oneLine = showSDocOneLine defaultSDocContext

-- | The operations on sort variables.
variableTests :: [Test]
variableTests =
  [ Test "sort variables: in order of first appearance" . pure $
      case macroVariables (macroOf [a, Macro (macroOf [a] (Returns b))] (Returns b)) of
        [x, y] | x == va, y == vb -> Passed
        vs -> FailedWith ("got " ++ show (length vs) ++ " variables"),
    Test "sort variables: substitution is done all at once" . pure $
      let got = substitute (Map.fromList [(va, b), (vb, a)]) (Tuple a b [])
       in if got == Tuple b a []
            then Passed
            else FailedWith ("got " ++ oneLine (pprSort got)),
    matches
      "a macro"
      (matchSort (macro [a] b) (macro [pair] expr'))
      (Matched [Fixed va (Returns pair), Fixed vb (Returns expr')]),
    matches
      "a macro of another arity"
      (matchSort (macro [a] b) (macro [expr', expr'] expr'))
      Clash,
    matches "a list and a leaf" (matchSort (List a) expr') Clash,
    matches
      "a clash anywhere"
      (matchSort (macro [List a] b) (macro [expr'] expr'))
      Clash,
    matches "two leaves" (matchSort expr' expr') (Matched []),
    matches
      "two Decls results"
      ( matchSort
          (Macro (macroOf [a] ReturnsDecls))
          (Macro (macroOf [Leaf VarSort] ReturnsDecls))
      )
      (Matched [Fixed va (Returns (Leaf VarSort))]),
    matches
      "a variable result and Decls"
      (matchResult (Returns b) ReturnsDecls)
      (Matched [Fixed vb ReturnsDecls]),
    matches "a list result and Decls" (matchResult (Returns (List b)) ReturnsDecls) Clash,
    -- A variable never stands for Local.
    matches "a variable and Local" (matchSort a (Leaf LocalSort)) Clash,
    matches "a variable and [Local]" (matchSort a freshListSort) Clash,
    matches "[a] and [Local]" (matchSort (List a) freshListSort) Clash,
    matches "[[a]] and [[Local]]" (matchSort (List (List a)) (List freshListSort)) Clash
  ]
  where
    matches n got want =
      Test ("sort variables: match " ++ n) . pure $
        if got == want then Passed else FailedWith ("got " ++ showMatch got)
    showMatch m = case m of
      Clash -> "Clash"
      Matched xs -> unwords [showVar x.variable ++ " := " ++ showResult x.value | x <- xs]
    showResult r = oneLine (pprResult r)
    showVar (SortVariable (LexicalFastString v)) = unpackFS v
    macroOf ps r = MacroSort {parameters = ps, result = r}
    macro ps r = Macro (macroOf ps (Returns r))
    expr' = Leaf ExprSort
    pair = Tuple expr' expr' []
    va = SortVariable (LexicalFastString (fsLit "a"))
    vb = SortVariable (LexicalFastString (fsLit "b"))
    a = Variable va
    b = Variable vb

-- | Tests of the reader, on signatures parsed from snippets. Imports
-- are made by hand: see 'libraries'.
readerTests :: Toolchain -> [Test]
readerTests tc =
  [ readsAs "every leaf" [] "Macro (Expr -> Ty -> Var -> Con -> Str -> Expr)" AsWritten,
    readsAs "a Decls result" [] "Macro (Expr -> Decls)" AsWritten,
    readsAs "lists, tuples, unit" [] "Macro ([Expr] -> (Expr, Var) -> () -> [[Ty]])" $
      AsWritten,
    readsAs "annotated" [] "Macro (Var ::: Ty -> (Var ::: Ty) ::: Ty)" AsWritten,
    readsAs "nested macros" [] "Macro (Macro (Expr -> Decls) -> Macro Ty -> Decls)" $
      AsWritten,
    readsAs "sort variables" [] "Macro (a -> Macro (a -> b) -> b)" AsWritten,
    readsAs "prefix built-ins" [] "Macro ([] Expr -> (,) Expr Ty -> Expr)" $
      Gives "Macro ([Expr] -> (Expr, Ty) -> Expr)",
    readsAs "a local shape" ["data Desc = Desc Con [Expr]"] "Macro (Desc -> Expr)" $
      AsWritten,
    readsAs "an imported shape" [] "Macro (Point -> Expr)" AsWritten,
    readsAs "a recursive shape" ["data Tree = Leaf Var | Node [Tree]"] "Macro Tree" $
      AsWritten,
    readsAs "a constructor declared infix" ["data P = Var `Pair` Var"] "Macro P" $
      AsWritten,
    readsAs "a synonym" ["type E = Expr"] "Macro E" (Gives "Macro Expr"),
    readsAs "a synonym with parameters" ["type Two a = (a, a)"] "Macro (Two Expr)" $
      Gives "Macro (Expr, Expr)",
    readsAs "an unused parameter" ["type Ignore x = Expr"] "Macro (Ignore Ty)" $
      Gives "Macro Expr",
    readsAs "a bare Macro" ["type M = Macro"] "M Expr" (Gives "Macro Expr"),
    readsAs "an arrow result" ["type R = Expr -> Expr"] "Macro (Ty -> R)" $
      Gives "Macro (Ty -> Expr -> Expr)",
    readsAs "a poly-kinded local synonym" ["type First a b = a"] "Macro (First Expr Ty)" $
      Gives "Macro Expr",
    readsAs "a poly-kinded imported synonym" [] "Macro (Const Point)" $
      Gives "Macro Expr",
    readsAs
      "nested synonyms"
      ["type Two a = (a, a)", "type Id a = a"]
      "Macro (Two (Two Expr) -> Id (Id Expr))"
      (Gives "Macro (((Expr, Expr), (Expr, Expr)) -> Expr)"),
    readsAs "a parameter applied" ["type Apply f = f Expr"] "Macro (Apply [])" $
      Gives "Macro [Expr]",
    readsAs
      "an unsaturated synonym as an argument"
      ["type Apply f = f Expr", "type Two a = (a, a)"]
      "Macro (Apply Two)"
      (Gives "Macro (Expr, Expr)"),
    readsAs "an unsaturated synonym as a sort" ["type Two a = (a, a)"] "Macro Two" $
      Gives "MalformedSignature WrongKind Two",
    readsAs "a cycle of synonyms" ["type A = B", "type B = A"] "Macro A" $
      Gives "MalformedSignature CyclicSynonym A",
    readsAs "a cycle in a shape" ["type A = B", "type B = A", "data D = D A"] "Macro D" $
      Gives "MalformedShape FieldCyclicSynonym D A",
    readsAs "wrong kinds in a shape" ["data D = D (Expr Expr)"] "Macro D" $
      Gives "MalformedShape FieldWrongKind D Expr Expr",
    readsAs
      "a wildcard binder"
      ["type W _ = Expr"]
      "Macro (W Ty)"
      (if tc.ghcMajor == "9.10" then NoParse else Gives "Macro Expr"),
    readsAs "Decls as a parameter" [] "Macro (Decls -> Expr)" (Gives declsHere),
    readsAs "Decls in a list" [] "Macro [Decls]" (Gives declsHere),
    readsAs "Decls in a shape field" ["data D = D Decls"] "Macro D" (Gives declsHere),
    readsAs "Decls through a synonym" ["type D = Decls"] "Macro (D -> Expr)" $
      Gives declsHere,
    readsAs "Decls as a result through a synonym" ["type D = Decls"] "Macro (Expr -> D)" $
      Gives "Macro (Expr -> Decls)",
    readsAs "a context" [] "Show a => Macro a" $
      Gives "MalformedSignature SignatureHasContext",
    readsAs "a forall" [] "forall a. Macro a" (Gives "MalformedSignature HasForall"),
    readsAs "a nested forall" [] "Macro ((forall a. a) -> Expr)" $
      Gives "MalformedSignature HasForall",
    readsAs "an arrow parameter" [] "Macro ((Expr -> Expr) -> Expr)" $
      Gives "MalformedSignature MisplacedArrow",
    readsAs "an arrow at the top" [] "Expr -> Expr" $
      Gives "MalformedSignature MisplacedArrow",
    readsAs "Int at the top" [] "Int" (Gives notMacro),
    readsAs "Expr at the top" [] "Expr" (Gives notMacro),
    readsAs "a constructor at the top" ["data R = Record Expr"] "Record" (Gives notMacro),
    readsAs "a variable applied" [] "Macro (a Expr)" (Gives otherType),
    readsAs "a promoted constructor" ["data R = Record Expr"] "Macro (Record -> Expr)" $
      Gives otherType,
    readsAs
      "a promoted constructor in a dropped argument"
      ["type Ignore x = Expr", "data R = Record Expr"]
      "Macro (Ignore Record)"
      (Gives "Macro Expr"),
    readsAs "a type literal" [] "Macro \"text\"" (Gives otherType),
    readsAs "a class" [] "Macro Show" (Gives "MalformedSignature NotASort"),
    readsAs "a family" [] "Macro (Fam Expr)" (Gives "MalformedSignature NotASort"),
    readsAs "type parameters" ["data P a = P a"] "Macro (P Expr)" $
      Gives (shape "TypeParameters"),
    readsAs "a context on a type" ["data Show Int => C = C Expr"] "Macro C" $
      Gives (shape "HasContext"),
    readsAs "a GADT" ["data G where G :: Expr -> G"] "Macro G" $
      Gives (shape "GadtConstructor"),
    readsAs "an existential" ["data X = forall a. X a"] "Macro X" $
      Gives (shape "ExistentialConstructor"),
    readsAs "a record" ["data R = R {r :: Expr}"] "Macro R" $
      Gives (shape "RecordSyntax"),
    readsAs "an operator" ["data O = Var :+ Var"] "Macro O" $
      Gives (shape "OperatorConstructor"),
    readsAs "a strictness mark" ["data S = S !Expr"] "Macro S" $
      Gives (shape "StrictnessMarks"),
    readsAs "the first flaw" ["data F a = F {f :: !a} | a :+ a"] "Macro (F Expr)" $
      Gives (shape "TypeParameters"),
    readsAs "record before operator" ["data F = F {f :: Expr} | Var :+ Var"] "Macro F" $
      Gives (shape "RecordSyntax"),
    readsAs "a field that is not a sort" [] "Macro Int" $
      Gives (shape "FieldNotASort Int Int#"),
    readsAs "a bad shape once" [] "Macro (Int -> Int -> Expr)" $
      Gives (shape "FieldNotASort Int Int#"),
    readsAs "a field of another package" ["data W = W Int"] "Macro W" $
      Gives (shape "FieldNotASort W Int"),
    readsAs "a list field of another package" ["data W = W [Int]"] "Macro W" $
      Gives (shape "FieldNotASort W [Int]"),
    readsAs "the same field twice" ["data W = W Int Int"] "Macro W" $
      Gives (shape "FieldNotASort W Int"),
    readsAs "one field, two bad types" ["data W = W (Int, Box)"] "Macro W" $
      Gives (shape "FieldNotASort W (Int, Box)"),
    readsAs "two different fields" ["data T = T Int [Int]"] "Macro T" $
      Gives (shape "FieldNotASort T Int" ++ " " ++ shape "FieldNotASort T [Int]"),
    readsAs
      "a bad type in two shapes"
      ["data A = A Int", "data B = B Int"]
      "Macro (A -> B -> Expr)"
      (Gives (shape "FieldNotASort A Int" ++ " " ++ shape "FieldNotASort B Int")),
    readsAs "a local shape in a field" ["data M = M W", "data W = W Int"] "Macro M" $
      Gives (shape "FieldNotASort W Int"),
    readsAs "a bad type, then in a field" ["data P = P Int"] "Macro (Int -> P -> Expr)" $
      Gives (shape "FieldNotASort Int Int#" ++ " " ++ shape "FieldNotASort P Int"),
    readsAs "in a field, then a bad type" ["data W = W Int"] "Macro (W -> Int -> Expr)" $
      Gives (shape "FieldNotASort W Int" ++ " " ++ shape "FieldNotASort Int Int#"),
    readsAs "a shape of another package" [] "Macro Box" $
      Gives (shape "FieldNotASort Box Int"),
    readsAs "a bad shape of another package in a field" ["data W = W Box"] "Macro W" $
      Gives (shape "FieldNotASort W Box"),
    readsAs "a good shape of another package in a field" ["data W = W Point"] "Macro W" $
      AsWritten,
    readsAs "a field that does not load" ["data W = W BadBox"] "Macro W" $
      Gives "MalformedSignature Unloadable Gone",
    readsAs "a recursive type of another package" ["data W = W IntList"] "Macro W" $
      Gives (shape "FieldNotASort W IntList"),
    readsAs "mutually recursive types of another package" ["data W = W Pong"] "Macro W" $
      Gives (shape "FieldNotASort W Pong"),
    readsAs "parameters of another package" ["data W = W (Opt Expr)"] "Macro W" $
      Gives (shape "FieldNotASort W Opt Expr"),
    readsAs "Decls in a shape of another package" ["data W = W DeclsBox"] "Macro W" $
      Gives declsHere,
    readsAs "no load after a bad type" ["data W = W (Int, BadBox)"] "Macro W" $
      Gives
        ( shape "FieldNotASort W (Int, BadBox)"
            ++ " MalformedSignature Unloadable Gone"
        ),
    readsAs "Decls after a bad type in a field" ["data W = W (Int, DeclsBox)"] "Macro W" $
      Gives (shape "FieldNotASort W (Int, DeclsBox)" ++ " " ++ declsHere),
    readsAs
      "a recursive type read again"
      ["data W = W IntList"]
      "Macro (W -> IntList -> Expr)"
      ( Gives
          (shape "FieldNotASort W IntList" ++ " " ++ shape "FieldNotASort IntList Int")
      ),
    -- A known gap: Ping Pong is one line too many.
    readsAs
      "mutually recursive types read again"
      ["data W = W Pong"]
      "Macro (W -> Ping -> Expr)"
      $ Gives
        ( unwords
            [ shape "FieldNotASort W Pong",
              shape "FieldNotASort Ping Pong",
              shape "FieldNotASort Ping Int"
            ]
        ),
    -- The cycle gap: Pong reads as fine, met inside the cycle.
    readsAs
      "a cycle through a replaced type"
      ["data W = W Ping"]
      "Macro (W -> Pong -> Expr)"
      (Gives (shape "FieldNotASort W Ping")),
    readsAs "an abstract type" [] "Macro Abstract" (Gives (shape "ThroughSourceImport")),
    readsAs "a name not in scope" [] "Macro Exprr" (Gives "blocked: NameNotInScope"),
    readsAs "an ambiguous name" [] "Macro Amb" (Gives "blocked: NameAmbiguous"),
    readsAs "a name not in scope in a shape" ["data D = D Feild"] "Macro D" $
      Gives "blocked: NameNotInScope",
    readsAs
      "a name not in scope in a dropped argument"
      ["type Ignore x = Expr"]
      "Macro (Ignore Bad)"
      $ Gives "blocked: NameNotInScope",
    readsAs "wrong kinds" [] "Macro Expr Expr" $
      Gives "MalformedSignature WrongKind Macro Expr Expr",
    readsAs "a type that does not load" [] "Macro Gone" $
      Gives "MalformedSignature Unloadable Gone",
    readsAs "every error" ["type Two a = (a, a)"] "Macro (Show -> [Two])" $
      Gives "MalformedSignature NotASort MalformedSignature WrongKind Two",
    readsAs "blocked wins" ["type Two a = (a, a)"] "Macro (Exprr -> Two)" $
      Gives "blocked: NameNotInScope",
    readsAs "a synonym applied to itself" ["type Ap f = f f"] "Macro (Ap Ap)" $
      Gives "MalformedSignature WrongKind Ap Ap",
    readsAs "a synonym that grows" ["type Ap f = [f f]"] "Macro (Ap Ap)" $
      Gives "MalformedSignature TooLarge",
    readsAs "a parameter given a list" ["type Ap f = f Expr"] "Macro (Ap [Expr])" $
      Gives "MalformedSignature WrongKind Ap [Expr]",
    readsAs "a parameter given unit" ["type Ap f = f Expr"] "Macro (Ap ())" $
      Gives "MalformedSignature WrongKind Ap ()",
    readsAs
      "a cycle through a kind signature"
      ["type A = (B :: Expr)", "type B = A"]
      "Macro A"
      (Gives "MalformedSignature CyclicSynonym A"),
    readsAs "a name not in scope in a kind" [] "Macro ((Exprr :: Expr) -> Expr)" $
      Gives "blocked: NameNotInScope",
    readsAs "a name not in scope in a context" [] "Show Exprr => Macro Expr" $
      Gives "blocked: NameNotInScope",
    readsAs "an empty record" ["data R = R {}"] "Macro R" AsWritten,
    readsAs "an empty forall" ["data F = forall. F Expr"] "Macro F" AsWritten,
    readsAs "an empty context" ["data C = () => C Expr"] "Macro C" AsWritten,
    readsAs "a kind with no arrow" ["data K :: Expr"] "Macro K" AsWritten,
    readsAs "a kind with an arrow" ["data K :: Expr -> Expr"] "Macro K" $
      Gives (shape "TypeParameters"),
    readsAs "a parameter given a kind" ["type Ap f = f Expr"] "Macro (Ap ([] :: Expr))" $
      Gives otherType,
    readsAs "a kind given an argument" ["type L = ([] :: Expr)"] "Macro (L Expr)" $
      Gives otherType,
    readsAs "a kind synonym with an arrow" kindArrow "Macro (G Expr)" $
      Gives (shape "TypeParameters"),
    readsAs "a kind synonym with an arrow, no argument" kindArrow "Macro G" $
      Gives (shape "TypeParameters"),
    readsAs "a kind synonym with no arrow" ["type K = Expr", "data H :: K"] "Macro H" $
      AsWritten,
    readsAs "a standalone forall" ["type V :: forall k. Expr", "data V = V"] "Macro V" $
      Gives (shape "TypeParameters"),
    readsAs "a standalone kind" ["type W :: Expr", "data W = W"] "Macro W" AsWritten,
    readsAs "pairs nested deep" ["type P a = (a, a)"] ("Macro (" ++ nested 14 ++ ")") $
      Gives ("Macro " ++ pairs 14),
    readsAs
      "a bad shape met second, in a cycle"
      ["data A = A B", "data B = B A Bad", "data Bad = Bad {x :: Expr}"]
      "Macro (A -> B -> Expr)"
      (Gives (shape "RecordSyntax"))
  ]
  where
    declsHere = "SortMismatch DeclsNotAResult"
    notMacro = "MalformedSignature NotMacroForm"
    otherType = "MalformedSignature NotASortType"
    shape p = "MalformedShape " ++ p
    kindArrow = ["type K = Expr -> Expr", "data G :: K"]
    -- P (P (... Expr)), n deep, and what it reads as.
    nested n
      | n <= (0 :: Int) = "Expr"
      | otherwise = "P (" ++ nested (n - 1) ++ ")"
    pairs n
      | n <= (0 :: Int) = "Expr"
      | otherwise = let p = pairs (n - 1) in "(" ++ p ++ ", " ++ p ++ ")"
    -- Read the signature m :: sig after the declarations.
    readsAs n decls sig want = Test ("reader: " ++ n) $ do
      parsed <- parseModuleText tc readerExtensions (snippet decls ("m :: " ++ sig))
      case (parsed, want) of
        (Nothing, NoParse) -> pure Passed
        (Nothing, _) -> pure (FailedWith "does not parse")
        (Just _, NoParse) -> pure (FailedWith "parses")
        (Just m, _) -> do
          got <- within readLimit (readSnippet m)
          let expected = case want of
                Gives w -> w
                _ -> sig
          pure $ case got of
            Nothing -> FailedWith "took too long"
            Just g
              | g == expected -> Passed
              | otherwise -> FailedWith ("got " ++ g)

-- | How long reading one snippet may take, in microseconds. Far more
-- than any needs: a reader that loops or blows up fails, not hangs.
readLimit :: Int
readLimit = 2000000

-- | A string, fully computed within a time limit (microseconds).
within :: Int -> String -> IO (Maybe String)
within limit str = timeout limit (evaluate (length str `seq` str))

-- | Tests that reading stays fast: shapes that all refer to each other,
-- and a synonym that unfolds to itself.
performanceTests :: Toolchain -> [Test]
performanceTests tc =
  [ Test "reader: many shapes that refer to each other" $ do
      let text = snippet shapes "m :: Macro (S1 -> Expr)"
      parsed <- parseModuleText tc readerExtensions text
      case parsed of
        Nothing -> pure (FailedWith "does not parse")
        Just m -> do
          got <- within readLimit (readSnippet m)
          pure $ case got of
            Nothing -> FailedWith "took too long"
            Just "Macro (S1 -> Expr)" -> Passed
            Just g -> FailedWith ("got " ++ g)
  ]
  where
    -- Twelve shapes, each with two fields of every other one.
    count = 12 :: Int
    name i = "S" ++ show i
    shapes =
      [ "data " ++ name i ++ " = " ++ name i ++ concatMap fields (others i)
      | i <- [1 .. count]
      ]
    others i = filter (/= i) [1 .. count]
    fields j = " " ++ name j ++ " " ++ name j

-- | What a reader test expects.
data Expect
  = -- | The sort, rendered as written.
    AsWritten
  | -- | This text: a rendered sort, or what went wrong.
    Gives String
  | -- | The snippet doesn't parse.
    NoParse

readerExtensions :: [String]
readerExtensions =
  [ "DataKinds",
    "GADTs",
    "ExistentialQuantification",
    "DatatypeContexts",
    "RankNTypes",
    "TypeAbstractions",
    "LiberalTypeSynonyms"
  ]

snippet :: [String] -> String -> String
snippet decls sig = unlines (["module Local where"] ++ decls ++ [sig])

-- | The resolver of a snippet: its definitions and the hand-made
-- imports.
snippetResolver :: HsModule GhcPs -> LocatedN RdrName -> Resolved
snippetResolver m = resolveAt (scope modLocal m.hsmodDecls libraries :| []) (Segment 1)

-- | What the reader knows for a snippet: what its own declarations
-- reach, and the hand-made imported ones.
snippetKnown :: HsModule GhcPs -> [Written] -> Known
snippetKnown m ws = known {cyclic = markCycles modLocal known.declared}
  where
    res = snippetResolver m
    local = localDeclared modLocal res m.hsmodDecls
    -- Lib's declarations are known from the start, as interfaces would
    -- give them.
    start = (emptyKnown modLocal) {declared = libDeclared}
    known =
      runIdentity
        ( gatherWith
            (\_ -> pure Lookup {declares = Unavailable, met = []})
            local
            start
            [e | r <- concatMap sources ws, Found e <- [r.found]]
        )

-- | The written type of the snippet's signature, if it has one.
snippetSignature :: HsModule GhcPs -> Maybe Written
snippetSignature m =
  case [t | L _ (SigD _ (TypeSig _ _ t)) <- m.hsmodDecls] of
    t : _ -> Just (fromSigType (snippetResolver m) t)
    [] -> Nothing

-- | The verdict on the snippet's signature, as text.
readSnippet :: HsModule GhcPs -> String
readSnippet m = case snippetSignature m of
  Just w -> describeVerdict (verdictOf (snippetKnown m [w]) (var "m") w)
  Nothing -> "no signature"

-- | A verdict as text: the sort, or what went wrong.
describeVerdict :: Signature.Verdict MacroSort -> String
describeVerdict v = case v of
  Signature.Readable s -> oneLine (pprMacroSort s)
  Signature.Blocked bs ->
    "blocked: " ++ unwords (map (reason . (.reason)) (NonEmpty.toList bs))
  Signature.Unreadable ds -> unwords (map diagnostic (NonEmpty.toList ds))
  where
    reason r = case r of
      NameNotInScope _ -> "NameNotInScope"
      NameAmbiguous _ _ -> "NameAmbiguous"
      InvolvesSuspended _ -> "InvolvesSuspended"
    diagnostic d = case d of
      MalformedSignature p ->
        "MalformedSignature " ++ case p.problem of
          NotASort _ -> "NotASort"
          HasForall -> "HasForall"
          MisplacedArrow -> "MisplacedArrow"
          SignatureHasContext -> "SignatureHasContext"
          NotMacroForm -> "NotMacroForm"
          NotASortType _ -> "NotASortType"
          WrongKind (Shown t) -> "WrongKind " ++ oneLine t
          CyclicSynonym n -> "CyclicSynonym " ++ occNameString (rdrNameOcc n)
          TooLarge -> "TooLarge"
          Unloadable n -> "Unloadable " ++ occNameString (rdrNameOcc n)
          NotInSource g -> "NotInSource " ++ occNameString g.name
      MalformedShape p ->
        "MalformedShape " ++ case p.problem of
          RecordSyntax -> "RecordSyntax"
          TypeParameters -> "TypeParameters"
          StrictnessMarks -> "StrictnessMarks"
          HasContext -> "HasContext"
          GadtConstructor -> "GadtConstructor"
          ExistentialConstructor -> "ExistentialConstructor"
          OperatorConstructor -> "OperatorConstructor"
          FieldNotASort (Shown t) ->
            unwords ["FieldNotASort", occNameString (rdrNameOcc p.shape), oneLine t]
          ThroughSourceImport -> "ThroughSourceImport"
          FieldWrongKind (Shown t) ->
            unwords ["FieldWrongKind", occNameString (rdrNameOcc p.shape), oneLine t]
          FieldCyclicSynonym n ->
            unwords
              [ "FieldCyclicSynonym",
                occNameString (rdrNameOcc p.shape),
                occNameString (rdrNameOcc n)
              ]
          FieldTooLarge -> "FieldTooLarge " ++ occNameString (rdrNameOcc p.shape)
      SortMismatch MkSortMismatch {problem = DeclsNotAResult _} ->
        "SortMismatch DeclsNotAResult"
      other -> nameOf other

-- | Hand-made imports for the reader tests: the sorts, and Lib and
-- Lib2, whose declarations are in 'libDeclared'.
libraries :: [ImportSpec]
libraries =
  [ imports "Macrame" (map sortEntity sortNames),
    imports "Lib" libExports,
    imports "Lib2" [Entity modLib2 (mkTcOcc "Amb")]
  ]
  where
    sortNames = ["Expr", "Ty", "Var", "Con", "Str", "Decls", "Macro", ":::"]
    libExports =
      [ libInt,
        libShow,
        libFam,
        libAbstract,
        libConst,
        libPoint,
        libGone,
        libAmb,
        libBox,
        libBadBox,
        libIntList,
        libPing,
        libPong,
        libOpt,
        libDeclsBox
      ]
    imports m es =
      ImportSpec
        { qualifier = mkModuleName m,
          unqualified = True,
          items = Nothing,
          exports = Just (Exports (map Single es)),
          source = False
        }

sortEntity :: String -> Entity
sortEntity n = Entity sortsModule (mkTcOcc n)

modLib, modLib2 :: Module
modLib = pkgModule "Lib"
modLib2 = pkgModule "Lib2"

libInt, libIntHash, libShow, libFam, libAbstract :: Entity
libConst, libPoint, libGone, libAmb :: Entity
libInt = Entity modLib (mkTcOcc "Int")
libIntHash = Entity modLib (mkTcOcc "Int#")
libShow = Entity modLib (mkTcOcc "Show")
libFam = Entity modLib (mkTcOcc "Fam")
libAbstract = Entity modLib (mkTcOcc "Abstract")

libConst = Entity modLib (mkTcOcc "Const")

libPoint = Entity modLib (mkTcOcc "Point")

libGone = Entity modLib (mkTcOcc "Gone")

libAmb = Entity modLib (mkTcOcc "Amb")

libBox, libBadBox, libIntList, libPing, libPong, libOpt, libDeclsBox :: Entity
libBox = Entity modLib (mkTcOcc "Box")
libBadBox = Entity modLib (mkTcOcc "BadBox")
libIntList = Entity modLib (mkTcOcc "IntList")
libPing = Entity modLib (mkTcOcc "Ping")
libPong = Entity modLib (mkTcOcc "Pong")
libOpt = Entity modLib (mkTcOcc "Opt")
libDeclsBox = Entity modLib (mkTcOcc "DeclsBox")

-- | What Lib declares, as Core would give it.
libDeclared :: Map.Map Entity Declared
libDeclared =
  Map.fromList
    [ (libInt, dataType [constructor "I#" [core libIntHash]]),
      (libIntHash, NotAType),
      (libShow, NotAType),
      (libFam, NotAType),
      (libAbstract, SourceOnly),
      -- type Const a = Expr, poly-kinded: only a is visible.
      ( libConst,
        Synonym
          SynonymDecl
            { parameters = [Just (SortVariable (LexicalFastString (fsLit "a")))],
              rhs = core (sortEntity "Expr")
            }
      ),
      (libPoint, dataType [constructor "Point" [core (sortEntity "Expr")]]),
      (libGone, Unavailable),
      (libAmb, dataType []),
      (libBox, dataType [constructor "Box" [core libInt]]),
      (libBadBox, dataType [constructor "BadBox" [core libGone]]),
      ( libIntList,
        dataType
          [constructor "Nil" [], constructor "Cons" [core libInt, core libIntList]]
      ),
      (libPing, dataType [constructor "Ping" [core libPong, core libInt]]),
      (libPong, dataType [constructor "Pong" [core libPing]]),
      -- data Opt a = Opt a
      ( libOpt,
        DataType
          DataDecl
            { parameters = HasParameters,
              flaws = [],
              constructors = [constructor "Opt" []]
            }
      ),
      (libDeclsBox, dataType [constructor "DeclsBox" [core (sortEntity "Decls")]])
    ]
  where
    constructor n fs = Constructor {name = Entity modLib (mkDataOcc n), fields = fs}
    dataType cs =
      DataType DataDecl {parameters = NoParameters, flaws = [], constructors = cs}
    core e =
      Written
        { at = Nothing,
          shown = Outputable.text (occNameString e.occ),
          form = Apply (Interface e) []
        }

-- | Tests of the names kept for the comparison with GHC.
recordedTests :: Toolchain -> [Test]
recordedTests tc =
  [ Test "recorded: signatures and the declarations they reach" $ do
      parsed <- parseModuleText tc readerExtensions recordedText
      pure $ case parsed of
        Nothing -> FailedWith "does not parse"
        Just m
          | Just w <- snippetSignature m ->
              let rs = recorded (snippetKnown m [w]) [w, w]
                  names = sort (map (showRdr . (.name)) rs)
                  fallbacks = [showRdr f.name | r <- rs, Just f <- [r.fallback]]
               in if names == wantNames && sort fallbacks == ["Feild", "Gen"]
                    then Passed
                    else FailedWith ("got " ++ show names ++ " and " ++ show fallbacks)
        Just _ -> FailedWith "no signature"
  ]
  where
    wantNames = sort ["Macro", "Desc", "Feild", "S", "Lib.Point", "Expr", "Gen"]

recordedText :: String
recordedText =
  unlines
    [ "module Local where",
      "data Desc = Desc Feild",
      "data Unused = Unused Foo",
      "type S = Lib.Point",
      "m :: Macro (Desc -> S -> a -> [] Expr -> Gen)"
    ]

-- | Tests of the comparison with GHC, with fallback spellings.
judgeTests :: [Test]
judgeTests =
  [ judged "judge: GHC finds only the type spelling" [ax] (Just []) $ \r -> case r of
      Just (AboutType (UnseenDefinition NotGenerated)) -> True
      _ -> False,
    judged "judge: GHC finds both spellings" [ax] (Just [bx]) $ \r -> case r of
      Just (AboutType (UnseenDefinition NotGenerated)) -> True
      _ -> False,
    judged "judge: GHC finds only the data spelling" [] (Just [bx]) $ \r -> case r of
      Just (AboutFallback (UnseenDefinition (GeneratedAt _))) -> True
      _ -> False,
    judged "judge: missed on both sides" [] (Just []) $ \r -> case r of
      Nothing -> True
      _ -> False,
    judged "judge: no fallback" [] Nothing $ \r -> case r of
      Nothing -> True
      _ -> False
  ]
  where
    -- The plugin found nothing, for either spelling.
    -- Only the data spelling counts as generated: each spelling is
    -- judged by its own name.
    judged n ghcType ghcData ok =
      Test n . pure $
        let answers w g = Answers {name = w, plugin = [], ghc = g}
            typeName = mkRdrUnqual (mkTcOcc "X")
            dataName = mkRdrUnqual (mkDataOcc "X")
            unseen w _
              | w == dataName = GeneratedAt noSrcSpan
              | otherwise = NotGenerated
            judgedAs = judgeNames unseen (answers typeName ghcType)
         in if ok (judgedAs (answers dataName <$> ghcData))
              then Passed
              else FailedWith "wrong result"

-- | The agreements are all equal, one per macro and shape of Defs.
agreed :: [Agreement] -> Verdict
agreed as
  | sort (map (.name) as) /= sort expected =
      FailedWith ("records for " ++ show (map (.name) as))
  | otherwise = case [a | a <- as, not a.same] of
      [] -> Passed
      bad -> FailedWith (unlines [a.name ++ ": " ++ a.sides | a <- bad])
  where
    expected =
      [ "localShape",
        "recursiveShape",
        "bool",
        "constr",
        "importedShape",
        "localSynonym",
        "importedSynonyms",
        "polyKinded",
        "bareMacro",
        "annotated",
        "nested",
        "nestedDecls",
        "variables",
        "lists",
        "tuples",
        "unit",
        "qualified",
        "shapes",
        "plainShapes",
        "nestedSynonyms",
        "tyOnly",
        "kindShapes",
        "KindSynonym",
        "Standalone",
        "Wrap",
        "Empty",
        "Two",
        "EmptyRecord",
        "NoForall",
        "NoContext",
        "Kinded",
        "Lifted",
        "Desc",
        "Tree",
        "Bool",
        "Constr",
        "RecordDesc"
      ]

-- | What the plugin reads in terms/read: the uses of module Read, then
-- the shapes of their tags, sorted. Module Tags has no use.
expectedTerms :: [String]
expectedTerms =
  [ "use: expand f (x :@ Local)",
    "use: expand f (x :@ Opt)",
    "use: expand f (x :@ T.Opt)",
    "use: expand f (x :@ Key \"a\" :@ Default (-1))",
    "use: expand f [y :@ Local, z]",
    "use: expand f (y :@ Opt, z :@ Named 1)",
    "use: expand f (y :@ Opt :: Int)",
    "use: expand f {e: \\ w -> Hole%0 | Hole%0 = w :@ Opt}",
    "use: expand f {e: Hole%0 + 1 | Hole%0 = v :@ Opt}",
    "use: expand g (Int :@ Opt)",
    "use: expand f (expand f (x :@ Opt))",
    "use: expand drop1 (type (Maybe Int))",
    "use: expand f [x, y]",
    "shape: Local Local Named Expr",
    "shape: Meta Key Str Default Expr",
    "shape: Opt Opt"
  ]
