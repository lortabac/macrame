-- | Made-up diagnostics, one for each constructor and reason, and test
-- plugins that report them. The rendering/all golden shows them all.
module Spec.Samples
  ( -- * Diagnostics
    samples,
    nameOf,

    -- * Plugins
    samplesPlugin,
    warningPlugin,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import GHC.Data.FastString (fsLit)
import GHC.Driver.Config.Diagnostic (initDiagOpts)
import GHC.Driver.Plugins (Plugin (..), defaultPlugin)
import GHC.Types.Name.Occurrence (mkDataOcc, mkTcOcc, mkVarOcc)
import GHC.Types.Name.Reader (RdrName, mkRdrQual, mkRdrUnqual)
import GHC.Types.SrcLoc (SrcSpan, mkSrcLoc, mkSrcSpan, noSrcSpan)
import GHC.Unit.Module (mkModuleName)
import GHC.Unit.Module.ModSummary (ModSummary (..))
import GHC.Utils.Outputable (text)
import Macrame.Internal.Diagnostic
import Macrame.Internal.Options
  ( BadNumber (..),
    LimitOption (..),
    MissingValue (..),
    OptionError (MissingValue, NotAPositiveNumber, UnexpectedValue, UnknownOption),
    SwitchOption (..),
    UnexpectedValue (..),
    UnknownOption (..),
    defaultOptions,
  )
import Macrame.Internal.Options qualified as Options
import Macrame.Internal.Report
  ( addToParsed,
    anyList,
    bodyFound,
    listNotFresh,
    patternFound,
    sortsOr,
    termFound,
  )
import Macrame.Internal.Sort (Leaf (..), Sort (..))

-- | A plugin that reports all 'samples' for every module.
samplesPlugin :: Plugin
samplesPlugin = reporting samples

-- | A plugin that reports one warning and nothing else.
warningPlugin :: Plugin
warningPlugin =
  reporting
    [ UnusedMacroParameter
        MkUnusedMacroParameter {at = pos 1, name = var "x", kind = HeadVariable}
    ]

reporting :: [Diagnostic] -> Plugin
reporting ds =
  defaultPlugin
    { parsedResultAction = \_ ms r ->
        pure (addToParsed (initDiagOpts ms.ms_hspp_opts) defaultOptions ds r)
    }

-- | Sample /i/ is at @Empty.hs:i:1@, so GHC prints them in this order.
-- Other positions are in other files, to tell them apart.
samples :: [Diagnostic]
samples = zipWith ($) builders (map pos [1 ..])

-- | The name of a diagnostic's constructor.
nameOf :: Diagnostic -> String
nameOf d = case d of
  MalformedMacroHead _ -> "MalformedMacroHead"
  MalformedMacroBody _ -> "MalformedMacroBody"
  MacroArityMismatch _ -> "MacroArityMismatch"
  MixedMacroKinds _ -> "MixedMacroKinds"
  DiscontiguousMacroClauses _ -> "DiscontiguousMacroClauses"
  MissingMacroSignature _ -> "MissingMacroSignature"
  MalformedSignature _ -> "MalformedSignature"
  MalformedNameBinding _ -> "MalformedNameBinding"
  MalformedEach _ -> "MalformedEach"
  MalformedSpread _ -> "MalformedSpread"
  FreshNameScope _ -> "FreshNameScope"
  ReservedName _ -> "ReservedName"
  MalformedMetadata _ -> "MalformedMetadata"
  MalformedShape _ -> "MalformedShape"
  QuotationInMacro _ -> "QuotationInMacro"
  MalformedExpand _ -> "MalformedExpand"
  UnknownMacro _ -> "UnknownMacro"
  AmbiguousMacro _ -> "AmbiguousMacro"
  WrongNumberOfArguments _ -> "WrongNumberOfArguments"
  SortMismatch _ -> "SortMismatch"
  AmbiguousSort _ -> "AmbiguousSort"
  UnknownTag _ -> "UnknownTag"
  AmbiguousTag _ -> "AmbiguousTag"
  ResolutionMismatch _ -> "ResolutionMismatch"
  UnknownType _ -> "UnknownType"
  AmbiguousType _ -> "AmbiguousType"
  NotLocalType _ -> "NotLocalType"
  UnsupportedDeclaration _ -> "UnsupportedDeclaration"
  NoMatchingMacroClause _ -> "NoMatchingMacroClause"
  ArgumentNotAName _ -> "ArgumentNotAName"
  NamePrefixMismatch _ -> "NamePrefixMismatch"
  MalformedMacroName _ -> "MalformedMacroName"
  AmbiguousName _ -> "AmbiguousName"
  MacroNameCaptured _ -> "MacroNameCaptured"
  MacroCycle _ -> "MacroCycle"
  MacroExpansionTooDeep _ -> "MacroExpansionTooDeep"
  MacroExpansionTooLarge _ -> "MacroExpansionTooLarge"
  IncompleteMacroClauses _ -> "IncompleteMacroClauses"
  UnusedMacroParameter _ -> "UnusedMacroParameter"
  UnusedMacroLocal _ -> "UnusedMacroLocal"
  GeneratedNameMismatch _ -> "GeneratedNameMismatch"
  MetadataOperatorInScope _ -> "MetadataOperatorInScope"
  SuspendedUseCompiled _ -> "SuspendedUseCompiled"
  BadPluginOption _ -> "BadPluginOption"

-- | Each builder takes the position where the diagnostic is reported.
builders :: [SrcSpan -> Diagnostic]
builders =
  -- Definitions
  [ \h -> MalformedMacroHead MkMalformedMacroHead {at = h, problem = NoMacroName},
    \h ->
      MalformedMacroHead
        MkMalformedMacroHead {at = h, problem = PatternNotAllowed (shown "!x")},
    \h -> MalformedMacroBody MkMalformedMacroBody {at = h, macro = var "swap"},
    \h ->
      MacroArityMismatch
        MkMacroArityMismatch
          { macro = var "swap",
            problem =
              ClausesDiffer
                MkClausesDiffer
                  { first = ClauseArity {at = loc "A.hs" 4 1, patterns = 1},
                    other = ClauseArity {at = h, patterns = 3}
                  }
          },
    \h ->
      MacroArityMismatch
        MkMacroArityMismatch
          { macro = var "swap",
            problem =
              SignatureDiffers
                MkSignatureDiffers
                  { signature = loc "A.hs" 3 1,
                    parameters = 1,
                    clause = ClauseArity {at = h, patterns = 3}
                  }
          },
    \h ->
      MixedMacroKinds
        MkMixedMacroKinds
          { macro = var "deriveShow",
            first = ClauseKind {at = loc "A.hs" 7 1, kind = DeclarationsBody},
            other = ClauseKind {at = h, kind = ExpressionBody}
          },
    \h ->
      MixedMacroKinds
        MkMixedMacroKinds
          { macro = var "listOf",
            first = ClauseKind {at = loc "A.hs" 7 1, kind = ExpressionBody},
            other = ClauseKind {at = h, kind = TypeBody}
          },
    \h ->
      DiscontiguousMacroClauses
        MkDiscontiguousMacroClauses
          { macro = var "swap",
            first = loc "A.hs" 4 1,
            apart = h
          },
    \h -> MissingMacroSignature MkMissingMacroSignature {at = h, macro = var "swap"},
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "swap", problem = NotASort (tc "Show")},
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "swap", problem = HasForall},
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "swap", problem = MisplacedArrow},
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "swap", problem = SignatureHasContext},
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "answer", problem = NotMacroForm},
    \h ->
      MalformedSignature
        MkMalformedSignature
          { at = h,
            macro = var "swap",
            problem = NotASortType (shown "Expr :: Type")
          },
    \h ->
      MalformedSignature
        MkMalformedSignature
          { at = h,
            macro = var "twoArguments",
            problem = WrongKind (shown "Macro Expr Expr")
          },
    \h ->
      MalformedSignature
        MkMalformedSignature
          { at = h,
            macro = var "cyclic",
            problem = CyclicSynonym (tc "A")
          },
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "deep", problem = TooLarge},
    \h ->
      MalformedSignature
        MkMalformedSignature {at = h, macro = var "pair", problem = Unloadable (tc "P")},
    \h ->
      MalformedSignature
        MkMalformedSignature
          { at = h,
            macro = var "pair",
            problem = NotInSource (globTc "A" "P")
          },
    \h -> MalformedNameBinding MkMalformedNameBinding {problem = NotANameBinding h},
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding
          { problem = Cycle MkCycle {at = h, names = con "Get" :| [con "Set"]}
          },
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding
          { problem = Cycle MkCycle {at = h, names = con "Get" :| []}
          },
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding
          { problem =
              BoundTwice
                MkBoundTwice
                  { name = con "Name",
                    first = loc "A.hs" 3 12,
                    second = h,
                    binders = MkBinders {first = Placeholder, second = Placeholder}
                  }
          },
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding
          { problem =
              BoundTwice
                MkBoundTwice
                  { name = var "field",
                    first = loc "A.hs" 3 16,
                    second = h,
                    binders = MkBinders {first = HeadVariable, second = Placeholder}
                  }
          },
    \h -> boundTwice h LoopVariable LoopVariable,
    \h -> boundTwice h HeadVariable LoopVariable,
    \h -> boundTwice h Placeholder LoopVariable,
    \h -> boundTwice h LoopVariable Placeholder,
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding
          { problem = UppercaseString MkUppercaseString {at = h, name = con "X"}
          },
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding {problem = ShowNotAtTop MkShowNotAtTop {at = h}},
    \h -> malformedEach h EachNotInFront,
    \h -> malformedEach h LoopLineNotSignature,
    \h -> malformedEach h EachNotOutermost,
    \h -> malformedEach h BadLoopQualifier,
    \h -> malformedEach h (FallibleGenerator (shown "Just x")),
    \h -> malformedEach h GuardedRepetition,
    \h -> malformedEach h EachPatternNotOne,
    \h -> malformedEach h NoQualifier,
    \h -> spread h (Misplaced LowerSpread),
    \h -> spread h (Misplaced UpperSpread),
    \h -> spread h InOtherForm,
    \h -> spread h InParentheses,
    \h -> spread h InStructure,
    \h -> spread h (MarkedField LowerSpread),
    \h -> spread h (MarkedField UpperSpread),
    \h -> spread h (InExpand LowerSpread),
    \h -> spread h (InExpand UpperSpread),
    \h -> spread h (SpreadInPattern NotConstructorArgument),
    \h -> spread h (SpreadInPattern OperandNotAName),
    \h -> spread h (SpreadInPattern InDefinition),
    \h -> spread h (SpreadInPattern InHiddenForm),
    \h -> spread h (SpreadInPattern InGenerator),
    -- Definitions and uses
    \h -> reserved h (KeywordMisused MacroWord Defined),
    \h -> reserved h (KeywordMisused ExpandWord Bound),
    \h -> reserved h (KeywordMisused MacroWord Imported),
    \h -> reserved h (KeywordMisused ExpandWord NamedMacro),
    \h -> reserved h MacroAsOrdinaryName,
    \h -> reserved h (LoopWordMisused Each LoopBound),
    \h -> reserved h (LoopWordMisused Spread LoopAsName),
    \h -> reserved h (LoopWordMisused EachCon LoopAsTag),
    \h -> reserved h (LoopWordMisused SpreadCon LoopNamedMacro),
    \h ->
      MalformedMetadata MkMalformedMetadata {at = h, problem = MixedOperator (var "+")},
    \h -> MalformedMetadata MkMalformedMetadata {at = h, problem = NotATag},
    \h -> shape h RecordSyntax,
    \h -> shape h TypeParameters,
    \h -> shape h StrictnessMarks,
    \h -> shape h HasContext,
    \h -> shape h GadtConstructor,
    \h -> shape h ExistentialConstructor,
    \h -> shape h OperatorConstructor,
    \h -> shape h (FieldNotASort (shown "Maybe Int")),
    \h ->
      MalformedShape
        MkMalformedShape {at = h, shape = tc "Desc", problem = ThroughSourceImport},
    \h -> shape h (FieldWrongKind (shown "Expr Expr")),
    \h -> shape h (FieldCyclicSynonym (tc "A")),
    \h -> shape h FieldTooLarge,
    \h -> QuotationInMacro MkQuotationInMacro {at = h, problem = QuotationNotWholeBody},
    \h -> QuotationInMacro MkQuotationInMacro {at = h, problem = QuotationInExpand},
    \h -> MalformedExpand MkMalformedExpand {at = h},
    \h ->
      UnknownMacro
        MkUnknownMacro {at = h, name = var "foo", reason = NotInScope AfterExpand},
    \h ->
      UnknownMacro
        MkUnknownMacro
          { at = h,
            name = var "foo",
            reason = NotInScope (AtParameter Argument {macro = var "map", position = 1})
          },
    \h ->
      UnknownMacro
        MkUnknownMacro
          { at = h,
            name = var "foo",
            reason = NotInScope (AtParameter Argument {macro = var "map", position = 12})
          },
    \h ->
      UnknownMacro
        MkUnknownMacro
          { at = h,
            name = var "foo",
            reason = NotInScope (AtSort (shown "Macro (Expr -> Expr)"))
          },
    \h -> UnknownMacro MkUnknownMacro {at = h, name = var "length", reason = NotAMacro},
    \h ->
      UnknownMacro
        MkUnknownMacro {at = h, name = var "swap", reason = OnlyThroughSource},
    \h ->
      UnknownMacro
        MkUnknownMacro {at = h, name = var "swap", reason = NoTable (mkModuleName "Lib")},
    \h ->
      UnknownMacro
        MkUnknownMacro {at = h, name = var "pair", reason = SortUnreadable (tc "P")},
    \h ->
      UnknownMacro
        MkUnknownMacro
          { at = h,
            name = var "pair",
            reason = TypeNotInSource (globTc "A" "P")
          },
    \h ->
      AmbiguousMacro
        MkAmbiguousMacro
          { at = h,
            name = var "swap",
            candidates = Alternatives (glob "A" "swap") (glob "B" "swap" :| [])
          },
    \h ->
      WrongNumberOfArguments
        MkWrongNumberOfArguments {at = h, macro = var "swap", arity = 1, given = 3},
    \h ->
      WrongNumberOfArguments
        MkWrongNumberOfArguments {at = h, macro = var "pair", arity = 2, given = 1},
    \h -> mismatch h (InArgument Argument {macro = var "allOf", position = 1}),
    \h -> mismatch h (InClauseBody (var "allOf")),
    \h -> bodyMismatch h "Expr" DeclarationsBody "",
    \h -> bodyMismatch h "Expr" TypeBody "",
    \h -> bodyMismatch h "Decls" ExpressionBody "(a, b)",
    \h -> mismatch h InTerm,
    \h -> mismatch h (ForName (var "x")),
    \h -> mismatch h InGeneratorList,
    \h -> termMismatch h InGeneratorList anyList (VariableTerm (shown "Expr")) "x",
    \h ->
      termMismatch
        h
        InSpreadList
        (sortsOr (map (List . Leaf) [ExprSort, VarSort, ConSort, StrSort, LocalSort]))
        (VariableTerm (shown "[Ty]"))
        "tys",
    \h -> mismatch h InNameExpressionOperand,
    \h -> mismatch h InPattern,
    \h -> mismatch h (InResult (var "allOf")),
    \h -> mismatch h (PassedByName (var "f")),
    \h ->
      termMismatch
        h
        (ForName (var "xs"))
        (sortsOr (map Leaf [ExprSort, VarSort, ConSort, StrSort, LocalSort]))
        (VariableTerm (shown "[Expr]"))
        "xs",
    \h ->
      termMismatch
        h
        (InResult (var "user"))
        (sortsOr [Leaf TySort, Leaf VarSort, Leaf ConSort])
        (UseTerm (shown "RecordDesc"))
        "expand user",
    \h ->
      termMismatch
        h
        (PassedByName (var "swap"))
        (shown "Macro (Expr -> Expr)")
        (MacroTerm (shown "Macro ((Expr, Expr) -> Expr)"))
        "swap",
    \h ->
      termMismatch
        h
        (InArgument Argument {macro = var "k", position = 1})
        (sortsOr [Leaf ExprSort])
        TypeTerm
        "Maybe Int",
    \h ->
      termMismatch
        h
        (ForName (var "e"))
        (sortsOr [Leaf VarSort, Leaf StrSort])
        (VariableTerm (shown "Expr"))
        "e",
    \h ->
      termMismatch
        h
        (ForName (var "label"))
        (sortsOr [Leaf VarSort])
        (PlaceholderTerm (shown "Str"))
        "label",
    \h ->
      termMismatch
        h
        (InResult (var "swap"))
        (shown "Decls")
        (UseTerm (shown "Expr"))
        "expand swap (1, 2)",
    \h ->
      termMismatch
        h
        (InArgument Argument {macro = var "def", position = 1})
        (sortsOr [Leaf VarSort])
        UppercaseName
        "Foo",
    \h ->
      termMismatch
        h
        (InArgument Argument {macro = var "enum", position = 1})
        (sortsOr [Leaf ConSort])
        LowercaseName
        "foo",
    \h ->
      termMismatch
        h
        (InArgument Argument {macro = var "def", position = 1})
        (sortsOr [Leaf VarSort])
        OperatorName
        "(+)",
    \h ->
      SortMismatch
        MkSortMismatch
          { problem =
              PassedMacroHasSortVariables
                MkPassedMacroHasSortVariables {at = h, name = var "f"}
          },
    \h -> SortMismatch MkSortMismatch {problem = DeclsNotAResult h},
    \h ->
      SortMismatch
        MkSortMismatch
          { problem =
              TwoSorts
                MkTwoSorts
                  { name = var "x",
                    first = SortAt {at = loc "A.hs" 3 5, sort = shown "Expr"},
                    second = SortAt {at = h, sort = shown "[Expr]"}
                  }
          },
    \h ->
      SortMismatch
        MkSortMismatch
          { problem =
              Mismatch
                MkMismatch
                  { at = h,
                    place = InPattern,
                    expected = shown "Var",
                    found = patternFound ListPattern (shown "[a, b]")
                  }
          },
    \h -> SortMismatch MkSortMismatch {problem = AnnotationNotAVariable h},
    \h ->
      SortMismatch
        MkSortMismatch
          { problem =
              WrongFieldCount
                MkWrongFieldCount {at = h, tag = con "Record", declared = 2, given = 1}
          },
    \h -> AmbiguousSort MkAmbiguousSort {at = h, macro = var "pair", variable = var "a"},
    \h -> UnknownTag MkUnknownTag {at = h, tag = con "Foo", reason = TagNotFound},
    \h -> UnknownTag MkUnknownTag {at = h, tag = con "P", reason = TagPatternSynonym},
    \h -> UnknownTag MkUnknownTag {at = h, tag = con "DI", reason = TagFamilyInstance},
    \h ->
      AmbiguousTag
        MkAmbiguousTag
          { at = h,
            tag = con "Foo",
            candidates =
              Alternatives (globCon "A" "Foo") (globCon "B" "Foo" :| [globCon "C" "Foo"])
          },
    \h -> disagreement h (One (glob "A" "x")) (GhcFound (One (glob "B" "x"))),
    \h -> disagreement h (One (glob "A" "x")) GhcNotInScope,
    \h -> disagreement h (One (glob "A" "x")) (GhcFound (Several (xs "B" "C"))),
    \h -> disagreement h (Several (xs "A" "B")) (GhcFound (One (glob "B" "x"))),
    \h -> disagreement h (Several (xs "A" "B")) GhcNotInScope,
    \h -> disagreement h (Several (xs "A" "B")) (GhcFound (Several (xs "A" "C"))),
    \h -> resolution h (UnseenDefinition (GeneratedAt (loc "App.hs" 18 1))),
    \h -> resolution h (UnseenDefinition NotGenerated),
    \h -> resolution h (UnseenCandidates (xs "A" "B")),
    \h -> resolution h (UnreportedAmbiguity (xs "A" "B")),
    -- Expansion
    \h ->
      NoMatchingMacroClause
        MkNoMatchingMacroClause {expansion = plain h, macro = glob "Lib" "swap"},
    \h ->
      ArgumentNotAName
        MkArgumentNotAName
          { expansion = plain h,
            name = mkRdrQual (mkModuleName "M") (mkVarOcc "x")
          },
    \h ->
      NamePrefixMismatch
        MkNamePrefixMismatch
          { expansion =
              Expansion
                { line =
                    Just
                      ClauseLine
                        { text = "dropPrefix \"user\" field",
                          at = loc "Lib.hs" 9 17
                        },
                  inner =
                    [Frame {macro = glob "Lib" "labelled", at = loc "Lib.hs" 14 22}],
                  use = Frame {macro = glob "Lib" "checked", at = h}
                },
            name = "accountId",
            prefix = "user"
          },
    \h -> macroName h (con "P") "x-y" NotAValidName,
    \h -> macroName h (var "p") "Foo" (WrongCase Lowercase),
    \h -> macroName h (var "p") "foo" (WrongCase Uppercase),
    \h -> macroName h (var "p") "where" ReservedWord,
    \h ->
      AmbiguousName
        MkAmbiguousName
          { expansion =
              Expansion
                { line = Just ClauseLine {text = "x", at = loc "Lib.hs" 9 17},
                  inner = [],
                  use = Frame {macro = glob "Lib" "swap", at = h}
                },
            name = var "x",
            inModule = mkModuleName "Lib",
            candidates = Alternatives (glob "A" "x") (glob "B" "x" :| [])
          },
    \h ->
      MacroNameCaptured
        MkMacroNameCaptured
          { expansion =
              Expansion
                { line = Just ClauseLine {text = "x", at = loc "Lib.hs" 6 18},
                  inner = [],
                  use = Frame {macro = glob "Lib" "swap", at = h}
                },
            name = var "x",
            binder = loc "A.hs" 5 9
          },
    \h -> MacroCycle MkMacroCycle {expansion = plain h, macro = glob "Lib" "loop"},
    \h ->
      MacroExpansionTooDeep
        MkMacroExpansionTooDeep
          { expansion =
              Expansion
                { line = Nothing,
                  inner =
                    [ Frame {macro = glob "Lib" "count", at = loc "Lib.hs" i 3}
                    | i <- [11, 10 .. 1]
                    ],
                  use = Frame {macro = glob "Lib" "count", at = h}
                },
            limit = 1000
          },
    \h ->
      MacroExpansionTooLarge
        MkMacroExpansionTooLarge
          { expansion = build h,
            macro = glob "Lib" "build",
            limit = TooManyExpansions 100000
          },
    \h ->
      MacroExpansionTooLarge
        MkMacroExpansionTooLarge
          { expansion = build h,
            macro = glob "Lib" "build",
            limit = TooManyNodes 1000000
          },
    -- Warnings
    \h ->
      IncompleteMacroClauses
        MkIncompleteMacroClauses
          { at = h,
            macro = var "swap",
            missing = shown "[]" :| [shown "(_ : _ : _)"],
            rest = AllShown
          },
    \h ->
      IncompleteMacroClauses
        MkIncompleteMacroClauses
          { at = h,
            macro = var "option",
            missing = shown "(Key _)" :| map shown ["(Default _)", "(Nest _)", "Opt"],
            rest = MoreNotShown
          },
    \h -> unusedParameter h HeadVariable,
    \h -> unusedParameter h Placeholder,
    \h -> unusedParameter h LoopVariable,
    \h ->
      UnusedMacroLocal
        MkUnusedMacroLocal
          { at = h,
            name = var "y",
            macro = var "swap",
            binder = PatternBinder
          },
    \h ->
      UnusedMacroLocal
        MkUnusedMacroLocal
          { at = h,
            name = var "y",
            macro = var "swap",
            binder = LetBinder
          },
    \h ->
      GeneratedNameMismatch
        MkGeneratedNameMismatch
          { at = h,
            name = var "x",
            resolvedTo = glob "A" "x",
            generatedAt = loc "A.hs" 7 3,
            generatedIn = ModuleLine,
            inModule = mkModuleName "App",
            writtenIn = mkModuleName "Desc"
          },
    \h ->
      GeneratedNameMismatch
        MkGeneratedNameMismatch
          { at = h,
            name = var "x",
            resolvedTo = glob "A" "x",
            generatedAt = loc "A.hs" 7 3,
            generatedIn = QuotationLine,
            inModule = mkModuleName "App",
            writtenIn = mkModuleName "Desc"
          },
    \h ->
      MetadataOperatorInScope
        MkMetadataOperatorInScope {at = h, source = DefinedIn (mkModuleName "App")},
    \h ->
      MetadataOperatorInScope
        MkMetadataOperatorInScope
          { at = h,
            source = ImportedFrom (mkModuleName "Data.Tagged")
          },
    -- Stand-ins
    \h ->
      SuspendedUseCompiled
        MkSuspendedUseCompiled {at = h, caught = AfterTypechecking},
    \h -> SuspendedUseCompiled MkSuspendedUseCompiled {at = h, caught = BeforeSplice},
    -- Options
    \h -> option h (UnknownOption MkUnknownOption {option = "foo"}),
    \h -> option h (MissingValue MkMissingValue {limit = MaxNodes}),
    \h ->
      option h . UnexpectedValue $
        MkUnexpectedValue {switch = DumpExpansions, value = "yes"},
    \h -> option h (NotAPositiveNumber BadNumber {limit = MaxDepth, value = "abc"}),
    \h ->
      option h . Options.TooLarge $
        BadNumber {limit = MaxExpansions, value = "99999999999999999999"},
    -- More cases for the helpers: lists, ordinals, a span with no file.
    \h ->
      MalformedNameBinding
        MkMalformedNameBinding
          { problem =
              Cycle MkCycle {at = h, names = con "Get" :| [con "Set", con "Put"]}
          },
    \h -> ordinalAt h 21,
    \h -> ordinalAt h 22,
    \h -> ordinalAt h 23,
    \h -> ordinalAt h 111,
    \h ->
      MacroNameCaptured
        MkMacroNameCaptured {expansion = plain h, name = var "x", binder = noSrcSpan},
    \h ->
      SortMismatch
        MkSortMismatch
          { problem =
              DeclsVariable
                MkDeclsVariable
                  { at = h,
                    term = shown "counter",
                    macro = var "applyTo",
                    variable = var "b"
                  }
          },
    -- A chain of 11 uses: one hidden.
    \h ->
      MacroExpansionTooDeep
        MkMacroExpansionTooDeep
          { expansion =
              Expansion
                { line =
                    Just ClauseLine {text = "expand count xs", at = loc "Lib.hs" 10 3},
                  inner =
                    [ Frame {macro = glob "Lib" "count", at = loc "Lib.hs" i 3}
                    | i <- [10, 9 .. 1]
                    ],
                  use = Frame {macro = glob "Lib" "count", at = h}
                },
            limit = 10
          },
    -- The limit is for the outermost use, 'build'; it runs out in a use
    -- in its argument.
    \h ->
      MacroExpansionTooLarge
        MkMacroExpansionTooLarge
          { expansion =
              Expansion
                { line = Just ClauseLine {text = "expand step x", at = loc "Lib.hs" 4 12},
                  inner = [Frame {macro = glob "Lib" "step", at = loc "Lib.hs" 4 12}],
                  use = Frame {macro = glob "Lib" "grow", at = h}
                },
            macro = glob "Lib" "build",
            limit = TooManyExpansions 50
          },
    -- The type named after descOf
    \h ->
      UnknownType
        MkUnknownType {reported = AtName h, name = tc "User", reason = NotDeclared},
    \h ->
      UnknownType
        MkUnknownType
          { reported = AtName h,
            name = tc "User",
            reason = DeclaredAfterSplice
          },
    \h ->
      UnknownType
        MkUnknownType
          { reported = AtName h,
            name = tc "Gen",
            reason = GeneratedByMacro (loc "App.hs" 30 1)
          },
    \h ->
      AmbiguousType
        MkAmbiguousType
          { reported = AtName h,
            name = tc "User",
            candidates = Alternatives (globTc "A" "User") (globTc "B" "User" :| [])
          },
    \h ->
      NotLocalType
        MkNotLocalType
          { reported = AtName h,
            name = tc "User",
            reason = ImportedType (globTc "Lib" "User")
          }
  ]
    ++ map
      unsupported
      [ HasTypeParameters,
        DatatypeContext,
        GadtSyntax,
        ExistentialVariables (con "Ex"),
        ConstructorContext (con "Cx"),
        ConstructorIsOperator (con ":+"),
        NotDataDeclaration TypeSynonym,
        NotDataDeclaration ClassDeclaration,
        NotDataDeclaration TypeFamily,
        NotDataDeclaration DataFamily,
        NotDataDeclaration TypeDataDeclaration,
        NotDataDeclaration OtherDeclaration
      ]
    -- The same, during expansion: the name arrived through 'wrap'.
    ++ [ \h ->
           UnknownType
             MkUnknownType
               { reported = throughWrap h,
                 name = tc "User",
                 reason = NotDeclared
               },
         \h ->
           UnknownType
             MkUnknownType
               { reported = throughWrap h,
                 name = tc "Late",
                 reason = DeclaredAfterSplice
               },
         \h ->
           UnknownType
             MkUnknownType
               { reported = throughWrap h,
                 name = tc "Colour",
                 reason = GeneratedByMacro (loc "App.hs" 12 1)
               },
         \h ->
           AmbiguousType
             MkAmbiguousType
               { reported = throughWrap h,
                 name = tc "User",
                 candidates = Alternatives (globTc "A" "User") (globTc "B" "User" :| [])
               },
         \h ->
           NotLocalType
             MkNotLocalType
               { reported = throughWrap h,
                 name = tc "User",
                 reason = ImportedType (globTc "Lib" "User")
               },
         \h ->
           NotLocalType
             MkNotLocalType
               { reported = throughWrap h,
                 name = tc "User",
                 reason = WrittenElsewhere (mkModuleName "Lib")
               },
         \h ->
           UnsupportedDeclaration
             MkUnsupportedDeclaration
               { reported = throughWrap h,
                 name = tc "Param",
                 declaredAt = loc "App.hs" 27 1,
                 feature = HasTypeParameters
               }
       ]
    -- A local binder of a body, where a name goes.
    ++ [ \h ->
           termMismatch
             h
             (InArgument Argument {macro = var "mkName", position = 2})
             (sortsOr [Leaf VarSort])
             LocalBinderTerm
             "o"
       ]
    -- Fresh lists.
    ++ [ \h ->
           MalformedNameBinding
             MkMalformedNameBinding
               { problem =
                   UppercaseFreshList MkUppercaseFreshList {at = h, name = con "Xs"}
               },
         \h -> misusedFresh h FreshNotAtTop,
         \h -> misusedFresh h FreshNotOneOperand,
         \h -> misusedFresh h FreshOperandNotAVariable,
         \h ->
           termMismatch
             h
             InNameExpressionOperand
             (sortsOr [Leaf VarSort, Leaf ConSort, Leaf StrSort])
             (PlaceholderTerm (shown "[Local]"))
             "xs",
         \h ->
           termMismatch h InFreshLocalsOperand anyList (VariableTerm (shown "Expr")) "e"
       ]
    -- Fresh lists in a pattern.
    ++ [ \h -> termMismatch h InSpreadList (shown "[Local]") UnboundName "ys",
         \h ->
           FreshNameScope
             MkFreshNameScope
               { at = h,
                 name = var "xs",
                 problem = SpreadTwice (loc "A.hs" 3 16)
               },
         \h -> scoped h "xs" NoSpread,
         \h -> scoped h "xs" (ReadOutsideScope (loc "A.hs" 3 16)),
         \h -> scoped h "xs" (ReadInOwnQualifier (loc "A.hs" 3 16)),
         \h -> scoped h "xs" ReadInSkippedForm,
         \h -> scoped h "x" LocalInSkippedForm,
         \h ->
           termMismatch
             h
             InGeneratorTail
             listNotFresh
             (PlaceholderTerm (shown "[Local]"))
             "xs",
         \h ->
           termMismatch
             h
             InSpreadTail
             (sortsOr (map (List . Leaf) [ExprSort, VarSort, ConSort, StrSort]))
             (PlaceholderTerm (shown "[Local]"))
             "xs"
       ]
  where
    scoped h n p = FreshNameScope MkFreshNameScope {at = h, name = var n, problem = p}
    throughWrap h =
      InExpansion
        Expansion
          { line = Just ClauseLine {text = "expand descOf T", at = loc "Lib.hs" 6 32},
            inner = [Frame {macro = glob "Macrame" "descOf", at = loc "Lib.hs" 6 32}],
            use = Frame {macro = glob "Lib" "wrap", at = h}
          }
    unsupported f h =
      UnsupportedDeclaration
        MkUnsupportedDeclaration
          { reported = AtName h,
            name = tc "T",
            declaredAt = loc "Shapes.hs" 5 1,
            feature = f
          }
    malformedEach h p = MalformedEach MkMalformedEach {at = h, problem = p}
    reserved h u = ReservedName MkReservedName {at = h, use = u}
    spread h p = MalformedSpread MkMalformedSpread {at = h, problem = p}
    shape h p = MalformedShape MkMalformedShape {at = h, shape = tc "Person", problem = p}
    mismatch h p =
      SortMismatch
        MkSortMismatch
          { problem =
              Mismatch
                MkMismatch
                  { at = h,
                    place = p,
                    expected = shown "[Expr]",
                    found = termFound ExpressionTerm (shown "xs")
                  }
          }
    termMismatch h p e k t =
      SortMismatch
        MkSortMismatch
          { problem =
              Mismatch
                MkMismatch
                  { at = h,
                    place = p,
                    expected = e,
                    found = termFound k (shown t)
                  }
          }
    bodyMismatch h r k t =
      SortMismatch
        MkSortMismatch
          { problem =
              Mismatch
                MkMismatch
                  { at = h,
                    place = InClauseBody (var "swap"),
                    expected = shown r,
                    found = bodyFound k t
                  }
          }
    resolution h p =
      ResolutionMismatch
        MkResolutionMismatch
          { at = h,
            name = var "x",
            inModule = mkModuleName "App",
            problem = p
          }
    disagreement h p g = resolution h (Disagreement MkDisagreement {plugin = p, ghc = g})
    xs a b = Alternatives (glob a "x") (glob b "x" :| [])
    plain = useOf "swap"
    build = useOf "build"
    useOf m h =
      Expansion {line = Nothing, inner = [], use = Frame {macro = glob "Lib" m, at = h}}
    macroName h p v problem =
      MalformedMacroName
        MkMalformedMacroName
          { expansion = plain h,
            placeholder = p,
            value = v,
            problem = problem
          }
    boundTwice h k1 k2 =
      MalformedNameBinding
        MkMalformedNameBinding
          { problem =
              BoundTwice
                MkBoundTwice
                  { name = var "x",
                    first = loc "A.hs" 3 16,
                    second = h,
                    binders = MkBinders {first = k1, second = k2}
                  }
          }
    misusedFresh h m =
      MalformedNameBinding
        MkMalformedNameBinding
          { problem = MisusedFreshLocals MkMisusedFreshLocals {at = h, misuse = m}
          }
    unusedParameter h k =
      UnusedMacroParameter MkUnusedMacroParameter {at = h, name = var "x", kind = k}
    option h e = BadPluginOption MkBadPluginOption {at = h, problem = e}
    ordinalAt h n =
      UnknownMacro
        MkUnknownMacro
          { at = h,
            name = var "foo",
            reason = NotInScope (AtParameter Argument {macro = var "map", position = n})
          }

pos :: Int -> SrcSpan
pos i = loc "Empty.hs" i 1

loc :: String -> Int -> Int -> SrcSpan
loc f l c = mkSrcSpan (mkSrcLoc (fsLit f) l c) (mkSrcLoc (fsLit f) l c)

var :: String -> RdrName
var = mkRdrUnqual . mkVarOcc

con :: String -> RdrName
con = mkRdrUnqual . mkDataOcc

tc :: String -> RdrName
tc = mkRdrUnqual . mkTcOcc

glob :: String -> String -> Global
glob m n = Global {home = mkModuleName m, name = mkVarOcc n}

globTc :: String -> String -> Global
globTc m n = Global {home = mkModuleName m, name = mkTcOcc n}

globCon :: String -> String -> Global
globCon m n = Global {home = mkModuleName m, name = mkDataOcc n}

shown :: String -> Shown
shown = Shown . text
