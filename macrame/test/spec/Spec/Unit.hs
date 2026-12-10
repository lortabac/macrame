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
import Data.Set qualified as Set
import GHC.Data.FastString (fsLit)
import GHC.Driver.Plugins (Plugin)
import GHC.Hs (HsModule (..), ImportDecl (..))
import GHC.Parser.Annotation (noLocA)
import GHC.Types.Name.Occurrence
  ( OccName,
    mkDataOcc,
    mkRecFieldOccFS,
    mkTcOcc,
    mkTyVarOcc,
    mkVarOcc,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), mkRdrQual, mkRdrUnqual)
import GHC.Types.SrcLoc (mkSrcLoc, mkSrcSpan, noSrcSpan, unLoc)
import GHC.Unit.Module
  ( Module,
    mkModule,
    mkModuleName,
    moduleName,
    moduleNameString,
    stringToUnit,
  )
import Macrame (plugin)
import Macrame.Internal.Diagnostic
  ( Control (..),
    Diagnostic (..),
    Level (..),
    LocalBinder (..),
    ResolutionProblem (..),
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
import Macrame.Internal.Resolve (Segment (..), Split (..), classify, segmentOf, segments)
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
import Macrame.Internal.Stub (stub)
import Spec.Diff (DiffLine (..), diff)
import Spec.Fixture (Fixture (..), loadFixture)
import Spec.Golden (Outcome (..), judge)
import Spec.Parse (parseModuleText)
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
    ++ importTests
    ++ resolveTests
    ++ syntaxTests tc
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
      case classify [ax, bx] [bx, ax] of
        Nothing -> Passed
        Just _ -> FailedWith "a difference",
    Test "classify: an unseen definition" . pure $
      case classify [] [ax] of
        Just UnseenDefinition -> Passed
        _ -> FailedWith "wrong reason",
    Test "classify: unseen candidates" . pure $
      case (classify [ax] [ax, bx], classify [] [ax, bx]) of
        (Just (UnseenCandidates _), Just (UnseenCandidates _)) -> Passed
        _ -> FailedWith "wrong reason",
    Test "classify: a disagreement" . pure $
      case (classify [ax] [bx], classify [ax] [], classify [ax, by] [ax, bx]) of
        (Just (Disagreement _), Just (Disagreement _), Just (Disagreement _)) -> Passed
        _ -> FailedWith "wrong reason",
    Test "resolve: a type variable never resolves" . pure $
      expect (entities (resolve (importScope [spec "A" True Nothing]) tyVar)) []
  ]
  where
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
      exports = Just (Exports exportsA)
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
