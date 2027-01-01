-- | How diagnostics look and how they reach GHC. All the wording of
-- the plugin's messages is here.
module Macrame.Internal.Report
  ( -- * Messages
    message,
    ghcDiagnostic,
    bodyFound,
    patternFound,
    termFound,
    foundLine,
    sortsOr,
    anyList,
    listNotFresh,

    -- * Reporting
    wanted,
    addToParsed,
    addToRenamed,
  )
where

import Control.Monad (when)
import Data.List (sortBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Driver.Plugins (ParsedResult (..), PsMessages (..))
import GHC.Parser.Errors.Types (PsMessage (..))
import GHC.Tc.Errors.Ppr ()
import GHC.Tc.Errors.Types (TcRnMessage (..))
import GHC.Tc.Types (TcM)
import GHC.Tc.Utils.Monad (addMessages, failIfErrsM)
import GHC.Types.Error
  ( DiagnosticMessage,
    DiagnosticReason (..),
    Messages,
    addMessage,
    emptyMessages,
    isEmptyMessages,
    mkPlainDiagnostic,
    mkSimpleUnknownDiagnostic,
    noHints,
    unionMessages,
  )
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
import GHC.Types.SrcLoc
  ( SrcSpan (..),
    leftmost_smallest,
    srcSpanFile,
    srcSpanStartCol,
    srcSpanStartLine,
  )
import GHC.Utils.Error (DiagOpts, mkPlainMsgEnvelope)
import GHC.Utils.Outputable
  ( Outputable,
    SDoc,
    char,
    colon,
    comma,
    doubleQuotes,
    empty,
    ftext,
    hsep,
    int,
    nest,
    parens,
    ppr,
    punctuate,
    text,
    vcat,
    (<+>),
    (<>),
  )
import Macrame.Internal.Diagnostic
import Macrame.Internal.Options
  ( BadNumber (..),
    LimitOption (..),
    MissingValue (..),
    OptionError (MissingValue, NotAPositiveNumber, UnexpectedValue, UnknownOption),
    Options,
    SwitchOption (..),
    UnexpectedValue (..),
    UnknownOption (..),
    WarningOption (..),
    defaultOptions,
    limitName,
    limitValue,
    optionNames,
    switchName,
    warningOn,
  )
import Macrame.Internal.Options qualified as Options
import Macrame.Internal.Sort (Sort, pprSort)
import Prelude hiding ((<>))

{- Note [How diagnostics reach GHC]

The plugin finds its problems in parsedResultAction. It adds them to
parsedResultMessages, as PsUnknownMessage envelopes, and GHC prints
them with the parser's own. An error there stops GHC before the
renamer.

The severity comes from the DiagnosticReason, through GHC's DiagOpts:

- errors: ErrorWithoutFlag;
- warnings with a GHC flag: WarningWithFlag, so -Wno-<flag> silences
  them and -Werror turns them into errors, as for GHC's own warnings;
- warnings with no GHC flag: WarningWithoutFlag. The plugin drops them
  itself when their option turns them off (see 'wanted').

Some problems are only found after renaming, in renamedResultAction or
typeCheckResultAction. Those go to the TcM messages, as
TcRnUnknownMessage envelopes, with the same severities. If one of them
is an error, the hook fails, so GHC stops after renaming, as it stops
after parsing for an error found there. A warning alone never stops
it, even one that -Werror turns into an error: GHC deals with that
itself.
-}

{- Note [Warnings next to errors]

When parsedResultAction returns errors, GHC throws them and drops the
warnings of the parse: they are printed only when no error is thrown.
So when there is an error, every warning (the parser's and the
plugin's) goes into psErrors too. Each envelope keeps its own severity,
so the warnings still print as warnings.
-}

{- Note [Layout]

GHC prints a diagnostic as its header (file:line:col: error:) and the
message, indented by 4. A one-line message that fits stays on the
header line; a longer one starts on the next line.

The first line of a message is "[Macrame]" and a sentence. Below it,
relative to the first line:

- position lines (file:line:col: what is there) are indented by 2,
  sorted by position;
- expected:/found: lines, notes and a quoted clause line are indented
  by 4;
- the expansion chain is indented by 2, innermost use first. A chain
  of more than 10 uses shows the 5 innermost, a line
  "... <n> more expansions ..." ("... 1 more expansion ..." for one),
  and the 5 outermost.
- A message's own lines (notes, position lines) come right after the
  first line; the quoted clause line and the chain come last.
-}

-- | Whether a diagnostic is reported under these options: the
-- warnings with no GHC flag can be turned off by an option.
wanted :: Options -> Diagnostic -> Bool
wanted opts d = case level d of
  Warning (ByOption w) -> warningOn opts w
  _ -> True

-- | Add diagnostics to a parse result. See Note [How diagnostics reach
-- GHC] and Note [Warnings next to errors].
addToParsed :: DiagOpts -> Options -> [Diagnostic] -> ParsedResult -> ParsedResult
addToParsed diagOpts opts ds r =
  r {parsedResultMessages = moved}
  where
    old = r.parsedResultMessages
    kept = filter (wanted opts) ds
    errs = foldr (addMessage . envelope) old.psErrors [d | d <- kept, isError d]
    warns = foldr (addMessage . envelope) old.psWarnings [d | d <- kept, not (isError d)]
    moved
      | isEmptyMessages errs = PsMessages {psWarnings = warns, psErrors = errs}
      | otherwise = PsMessages {psWarnings = none, psErrors = unionMessages errs warns}
    none :: Messages PsMessage
    none = emptyMessages
    envelope d =
      mkPlainMsgEnvelope
        diagOpts
        (location d)
        (PsUnknownMessage (mkSimpleUnknownDiagnostic (ghcDiagnostic d)))

-- | Report diagnostics found after renaming. See
-- Note [How diagnostics reach GHC].
addToRenamed :: DiagOpts -> Options -> [Diagnostic] -> TcM ()
addToRenamed diagOpts opts ds = do
  addMessages (foldr (addMessage . envelope) emptyMessages kept)
  when (any isError kept) failIfErrsM
  where
    kept = filter (wanted opts) ds
    envelope d =
      mkPlainMsgEnvelope
        diagOpts
        (location d)
        (TcRnUnknownMessage (mkSimpleUnknownDiagnostic (ghcDiagnostic d)))

-- | A diagnostic as GHC's diagnostic message.
ghcDiagnostic :: Diagnostic -> DiagnosticMessage
ghcDiagnostic d = mkPlainDiagnostic reason noHints (message d)
  where
    reason = case level d of
      Error -> ErrorWithoutFlag
      Warning (ByFlag f) -> WarningWithFlag f
      Warning (ByOption _) -> WarningWithoutFlag

-- | The text of a diagnostic. See Note [Layout].
message :: Diagnostic -> SDoc
message d = case d of
  MalformedMacroHead p -> line $ case p.problem of
    NoMacroName ->
      text "A macro clause needs an unqualified lowercase name after 'macro'"
    PatternNotAllowed t ->
      text "A macro clause cannot have the pattern" <+> quoted (shown t)
  MalformedMacroBody p ->
    line $
      text "A clause of"
        <+> q p.macro
        <> text " has guards; macro clauses cannot have guards"
  MacroArityMismatch p -> case p.problem of
    ClausesDiffer c ->
      lines'
        ( text "The clauses of"
            <+> q p.macro
            <+> text "have different numbers of patterns"
        )
        ( positionLines
            [ (c.first.at, count c.first.patterns "pattern"),
              (c.other.at, count c.other.patterns "pattern")
            ]
        )
    SignatureDiffers s ->
      lines'
        ( text "A clause of"
            <+> q p.macro
            <+> text "has"
            <+> count s.clause.patterns "pattern"
            <> text ", but its signature has"
            <+> count s.parameters "parameter"
        )
        (positionLines [(s.signature, text "signature"), (s.clause.at, text "clause")])
  MixedMacroKinds p ->
    lines'
      (text "The clauses of" <+> q p.macro <+> text "have different kinds of body")
      (positionLines [(k.at, bodyKind k.kind) | k <- [p.first, p.other]])
  DiscontiguousMacroClauses p ->
    lines'
      (text "The clauses of" <+> q p.macro <+> text "are not in one block")
      ( positionLines
          [ (p.first, text "first clause"),
            (p.apart, text "this clause, after other declarations")
          ]
      )
  MissingMacroSignature p ->
    line (text "The macro" <+> q p.macro <+> text "has no signature")
  MalformedSignature p -> signatureMessage p.macro p.problem
  MalformedNameBinding p -> case p.problem of
    NotANameBinding _ ->
      line (text "A name binding must have the form 'Placeholder = name expression'")
    Cycle c -> line $ case c.names of
      n :| [] -> text "The name binding of" <+> q n <+> text "depends on itself"
      ns ->
        text "The name bindings of"
          <+> listAnd (map q (NonEmpty.toList ns))
          <+> text "depend on each other in a cycle"
    BoundTwice b ->
      lines'
        (q b.name <+> text "is bound twice")
        (positionLines [(b.first, text firstLine), (b.second, text secondLine)])
      where
        (firstLine, secondLine) = case (b.binders.first, b.binders.second) of
          (Placeholder, Placeholder) -> ("first binding", "second binding")
          (LoopVariable, LoopVariable) -> ("first binding", "second binding")
          (x, y) -> (binderLine x, binderLine y)
        binderLine k = case k of
          HeadVariable -> "head variable"
          Placeholder -> "name binding"
          LoopVariable -> "loop variable"
    UppercaseString u ->
      line (text "The string placeholder" <+> q u.name <+> text "must be lowercase")
    ShowNotAtTop _ -> line (text "'show' can only stand at the top of a name binding")
    UppercaseFreshList u ->
      line (text "The fresh list" <+> q u.name <+> text "must be lowercase")
    MisusedFreshLocals m -> line . text $ case m.misuse of
      FreshNotAtTop -> "'freshLocals' can only stand at the top of a name binding"
      FreshNotOneOperand ->
        "'freshLocals' must be applied to one operand, as in 'xs = freshLocals list'"
      FreshOperandNotAVariable ->
        "The operand of 'freshLocals' must be a head variable or a loop variable"
  MalformedEach p -> line $ case p.problem of
    EachNotInFront ->
      text "'each' must stand in front of a list comprehension or a prefix equation"
    LoopLineNotSignature ->
      text
        "A loop that stands as a line of a declaration body must produce \
        \signatures, 'name :: Type'"
    EachNotOutermost ->
      text "'Each' must be the outermost word of a case alternative's pattern"
    BadLoopQualifier ->
      text "A qualifier of a loop must be a generator or a 'let' of name bindings"
    FallibleGenerator t ->
      text "The generator pattern"
        <+> quoted (shown t)
        <+> text "can fail on an element of its list"
    GuardedRepetition ->
      text
        "A repeated equation or alternative cannot have several guarded \
        \right-hand sides"
    EachPatternNotOne ->
      text
        "'Each' must be followed by one pattern, as in 'Each (a : as)' or \
        \'Each Con a b'"
    NoQualifier -> text "A loop must have at least one qualifier"
  MalformedSpread p -> line $ case p.problem of
    Misplaced LowerSpread ->
      text
        "'spread' can only be an argument, or an element of a list, a tuple, a \
        \deriving clause, a context or a record declaration"
    Misplaced UpperSpread ->
      text
        "'Spread' can only be a constructor of a 'data' declaration, as in \
        \'data T = Spread xs', or an argument of a constructor pattern, as in \
        \'C (Spread xs)'"
    InOtherForm ->
      text
        "'spread' cannot be a component of an unboxed or promoted tuple or of a \
        \tuple section, an element of an enumeration, the element of a \
        \comprehension, an argument after '@', or the operand of another spread"
    InParentheses -> text "'spread' cannot be put in parentheses here"
    InStructure ->
      text
        "'spread' cannot be part of a tuple or tag that is read as a structure, \
        \not as code"
    MarkedField LowerSpread ->
      text
        "A field made by 'spread' cannot have a strictness mark or an UNPACK or \
        \NOUNPACK pragma"
    MarkedField UpperSpread ->
      text
        "The field of 'Spread' cannot have a strictness mark or an UNPACK or \
        \NOUNPACK pragma"
    InExpand f -> spreadForm f <+> text "cannot be a direct argument of 'expand'"
    SpreadInPattern NotConstructorArgument ->
      text
        "In a pattern, 'Spread' can only be an argument of a constructor in \
        \prefix form, as in 'C (Spread xs)'"
    SpreadInPattern OperandNotAName ->
      text
        "In a pattern, the operand of 'Spread' must be the name of a fresh list, \
        \as in 'C (Spread xs)'"
    SpreadInPattern InDefinition ->
      text
        "'Spread' binds local variables, so it cannot be in a pattern binding at \
        \the top level of a declaration body, or in a class or instance body"
    SpreadInPattern InHiddenForm ->
      text
        "'Spread' cannot be in a pattern inside arrow notation, a Template \
        \Haskell splice or a pattern synonym declaration"
    SpreadInPattern InGenerator ->
      text "'Spread' cannot be in the pattern of a generator of a loop"
  FreshNameScope p -> case p.problem of
    SpreadTwice first ->
      lines'
        ( text "The fresh list"
            <+> q p.name
            <+> text "can be the operand of only one 'Spread'"
        )
        ( positionLines
            [(first, text "first 'Spread'"), (p.at, text "this 'Spread'")]
        )
    NoSpread ->
      line $
        text "The fresh list"
          <+> q p.name
          <+> text "is read, but no 'Spread' in a pattern binds it"
    ReadOutsideScope bound ->
      lines'
        ( text "The fresh list"
            <+> q p.name
            <+> text "is read outside the scope of the pattern that binds it"
        )
        (positionLines [(bound, text "the 'Spread'"), (p.at, text "the read")])
    ReadInOwnQualifier bound ->
      lines'
        ( text "The fresh list"
            <+> q p.name
            <+> text "is read in a qualifier of the loop that repeats its 'Spread'"
        )
        (positionLines [(bound, text "the 'Spread'"), (p.at, text "the read")])
    ReadInSkippedForm ->
      line $
        text "The fresh list"
          <+> q p.name
          <+> text
            "cannot be read inside arrow notation, a Template Haskell splice or a \
            \pattern synonym declaration"
    LocalInSkippedForm ->
      line $
        text "The loop variable"
          <+> q p.name
          <+> text
            "holds a fresh name, so it cannot be written inside arrow notation or a \
            \Template Haskell splice"
  ReservedName p -> line $ case p.use of
    KeywordMisused k u ->
      quoted (keyword k) <+> text "is reserved and cannot be" <+> keywordUse u
    MacroAsOrdinaryName ->
      text "'macro' is reserved and cannot be used as an ordinary name"
    LoopWordMisused w u ->
      quoted (loopWord w)
        <+> text "is reserved and cannot be"
        <+> loopWordUse u
        <+> text "in a macro clause"
  MalformedMetadata p -> line $ case p.problem of
    MixedOperator op ->
      text "':@' cannot be mixed with" <+> q op <+> text "in one operator chain"
    NotATag ->
      text "The right side of ':@' must be a tag, alone or applied to its fields"
  MalformedShape p -> line $ case p.problem of
    FieldTooLarge ->
      q p.shape
        <+> text "cannot be a shape: unfolding the type synonyms of a field takes"
        <+> text "too many steps"
    problem -> q p.shape <+> text "cannot be a shape: it" <+> shapeProblem problem
  QuotationInMacro p -> line $ case p.problem of
    QuotationNotWholeBody ->
      text
        "A quotation can only be the whole body of a macro, as [d| ... |] \
        \or [t| ... |]"
    QuotationInExpand -> text "A quotation cannot be an argument of 'expand'"
  MalformedExpand _ -> line (text "'expand' must be applied to the name of a macro")
  UnknownMacro p -> unknownMacro p.name p.reason
  AmbiguousMacro p ->
    line $
      text "The macro name"
        <+> q p.name
        <+> text "is ambiguous: it could be"
        <+> alternatives p.candidates
  WrongNumberOfArguments p ->
    line $
      q p.macro
        <+> text "takes"
        <+> count p.arity "argument"
        <> text ", but is given"
        <+> int p.given
  SortMismatch p -> case p.problem of
    Mismatch m ->
      lines'
        (text "Wrong sort" <+> place m.place)
        [ nest 4 (text "expected:" <+> shown m.expected),
          nest 4 (text "found:    " <> shown m.found)
        ]
    PassedMacroHasSortVariables v ->
      line $
        text "The macro"
          <+> q v.name
          <+> text "has sort variables, so it cannot be passed by name"
    DeclsVariable v ->
      line $
        quoted (shown v.term)
          <+> text "returns Decls, but the sort variable"
          <+> q v.variable
          <+> text "of"
          <+> q v.macro
          <+> text "cannot be Decls"
    DeclsNotAResult _ -> line (text "'Decls' can only be the result of a signature")
    TwoSorts t ->
      lines'
        (text "The variable" <+> q t.name <+> text "has two different sorts")
        (positionLines [(s.at, shown s.sort) | s <- [t.first, t.second]])
    AnnotationNotAVariable _ ->
      line
        ( text
            "The right side of '::' in a pattern must be a lowercase variable or '_'"
        )
    WrongFieldCount w ->
      line $
        text "The tag"
          <+> q w.tag
          <+> text "takes"
          <+> count w.declared "field"
          <> text ", but is given"
          <+> int w.given
  AmbiguousSort p ->
    line $
      text "No argument of"
        <+> q p.macro
        <+> text "fixes its sort variable"
        <+> q p.variable
  UnknownTag p -> line $ case p.reason of
    TagNotFound ->
      text "The tag" <+> q p.tag <+> text "is not a data constructor in scope"
    TagPatternSynonym ->
      text "The tag" <+> q p.tag <+> text "is a pattern synonym, not a data constructor"
    TagFamilyInstance ->
      text "The tag"
        <+> q p.tag
        <+> text "is a constructor of a data family instance, which cannot be a shape"
  AmbiguousTag p ->
    line $
      text "The tag"
        <+> q p.tag
        <+> text "is ambiguous: it could be"
        <+> alternatives p.candidates
  ResolutionMismatch p -> case p.problem of
    Disagreement a ->
      lines'
        ( text "The plugin"
            <+> pluginAnswer p.name a.plugin
            <> text ", but GHC"
            <+> ghcAnswer a.ghc
        )
        [bugNote]
    UnseenDefinition (GeneratedAt at) ->
      lines'
        ( text "Macros cannot use"
            <+> q p.name
            <> text ": the use at"
            <+> position at
            <+> text "generates it"
        )
        [ nest 4 $
            text "A macro signature or a shape can only name types that the source"
              <+> text "of module"
              <+> q p.inModule
              <+> text "defines or imports, not a type a macro generates."
        ]
    UnseenDefinition NotGenerated ->
      lines'
        ( text "Macros cannot use"
            <+> q p.name
            <> text ": it is defined by something macros can't see, such as a"
            <+> text "Template Haskell splice"
        )
        [ nest 4 $
            text "Macros only see the names that the source of module"
              <+> q p.inModule
              <+> text "defines or imports."
        ]
    UnreportedAmbiguity c ->
      line (q p.name <+> text "is ambiguous: it could be" <+> alternatives c)
    UnseenCandidates c ->
      lines'
        (q p.name <+> text "is ambiguous: it could be" <+> alternatives c)
        [ nest 4 $
            text "Some of these come from a Template Haskell splice or an expansion."
        ]
  UnknownType p -> case p.reason of
    NotDeclared ->
      typeNamed p.reported $
        q p.name
          <+> text "is not a type in scope;"
          <+> descOf
          <+> text "needs the name of a data type declared in this module"
    DeclaredAfterSplice ->
      typeNamed'
        p.reported
        (q p.name <+> text "is not a type in scope here")
        [ nest 4 $
            text "A name written before a Template Haskell splice cannot see"
              <+> q p.name
              <> text ", which is declared after it."
        ]
    GeneratedByMacro at ->
      typeNamed'
        p.reported
        ( q p.name
            <+> text "is not a type in scope: the use at"
            <+> position at
            <+> text "generates it"
        )
        [ nest 4 $
            descOf
              <+> text "cannot describe a generated type;"
              <+> text "use the description given to that use instead"
        ]
  AmbiguousType p ->
    typeNamed p.reported $
      text "The type name"
        <+> q p.name
        <+> text "is ambiguous: it could be"
        <+> alternatives p.candidates
  NotLocalType p -> typeNamed p.reported $ case p.reason of
    ImportedType g ->
      q p.name
        <+> text "refers to"
        <+> global g
        <> text ", declared in another module;"
        <+> onlyLocal
    WrittenElsewhere m ->
      q p.name
        <+> text "is written in module"
        <+> ppr m
        <> text ", so it cannot name a type of this module;"
        <+> onlyLocal
  UnsupportedDeclaration p ->
    typeNamed'
      p.reported
      ( descOf
          <+> text "cannot describe"
          <+> q p.name
          <> colon
          <+> unsupportedFeature p.feature
      )
      ( positionLines
          [(p.declaredAt, text "the declaration of" <+> q (rdrNameOcc p.name))]
      )
  NoMatchingMacroClause p ->
    expanded p.expansion $
      text "No clause of" <+> quoted (ppr p.macro.name) <+> text "matches its arguments"
  ArgumentNotAName p ->
    expanded p.expansion $
      q p.name
        <+> text "is a binder or part of a name expression, so it cannot be qualified"
  NamePrefixMismatch p ->
    expanded p.expansion $
      text "The name"
        <+> quoted (text p.name)
        <+> text "does not start with"
        <+> doubleQuotes (text p.prefix)
  MalformedMacroName p ->
    expanded p.expansion $
      text "The placeholder"
        <+> q p.placeholder
        <+> text "gives"
        <+> doubleQuotes (text p.value)
        <> case p.problem of
          NotAValidName -> text ", which is not a valid name"
          WrongCase c -> text ", but it must give" <+> nameCase c <+> text "name"
          ReservedWord -> text ", which is reserved"
  AmbiguousName p ->
    expanded p.expansion $
      q p.name
        <> text ", written in a body in module"
        <+> q p.inModule
        <> text ", is ambiguous there: it could be"
        <+> alternatives p.candidates
  MacroNameCaptured p ->
    expanded p.expansion $
      text "The name"
        <+> q p.name
        <+> text
          "from a clause lands inside the scope of a local variable of the \
          \same name, bound at"
        <+> position p.binder
  MacroCycle p ->
    expanded p.expansion $
      quoted (ppr p.macro.name)
        <+> text "is used again with the same arguments while it is being expanded"
  MacroExpansionTooDeep p ->
    expanded p.expansion $
      text "Expansions are nested more than"
        <+> int p.limit
        <+> text "deep;"
        <+> limitHint MaxDepth
  MacroExpansionTooLarge p ->
    expanded p.expansion $
      text "Expanding"
        <+> quoted (ppr p.macro.name)
        <+> case p.limit of
          TooManyExpansions n ->
            text "takes more than"
              <+> int n
              <+> text "expansions;"
              <+> limitHint MaxExpansions
          TooManyNodes n ->
            text "handles a term of more than"
              <+> int n
              <+> text "syntax nodes;"
              <+> limitHint MaxNodes
  IncompleteMacroClauses p ->
    lines'
      ( text "The clauses of"
          <+> q p.macro
          <+> text "do not cover every argument its signature allows"
      )
      ( [nest 4 (text "not matched:" <+> shown m) | m <- NonEmpty.toList p.missing]
          ++ [nest 4 (text "...") | MoreNotShown <- [p.rest]]
      )
  UnusedMacroParameter p ->
    line $
      text "The"
        <+> parameterKind p.kind
        <+> q p.name
        <+> text "is not used in its clause"
  UnusedMacroLocal p ->
    line $
      text "The local binder"
        <+> q p.name
        <+> text "is not used in the body of"
        <+> q p.macro
  GeneratedNameMismatch p ->
    lines'
      ( q p.name
          <> text ", written in a body in module"
          <+> q p.writtenIn
          <> text ", refers to"
          <+> global p.resolvedTo
          <> text ", but the use at"
          <+> position p.generatedAt
          <+> text "generates a top-level"
          <+> q p.name
          <+> linePlace p.generatedIn
          <+> q p.inModule
      )
      [turnOff WarnGeneratedNameMismatch]
  MetadataOperatorInScope p ->
    lines'
      ( case p.source of
          DefinedIn m ->
            text "Module"
              <+> q m
              <+> text "defines an operator ':@', which macros read as metadata"
          ImportedFrom m ->
            text "The import of"
              <+> q m
              <+> text "brings an operator ':@' into scope, which macros read as metadata"
      )
      [turnOff WarnMetadataOperator]
  SuspendedUseCompiled p -> case p.caught of
    AfterTypechecking ->
      lines'
        ( text "This use of a suspended macro was compiled: nothing reported the name"
            <+> text "that suspended the macro"
        )
        [bugNote]
    BeforeSplice ->
      lines'
        ( text "This use of a suspended macro is in a splice that GHC is about to run:"
            <+> text "nothing reported the name that suspended the macro"
        )
        [bugNote]
  BadPluginOption p -> line (optionError p.problem)
  where
    expanded e first = lines' first (clauseLine e ++ chainLines e)
    -- The message's own lines, then the quoted line and the chain.
    typeNamed r first = typeNamed' r first []
    typeNamed' r first own = lines' first (own ++ typeChain r)
    typeChain r = case r of
      AtName _ -> []
      InExpansion e -> clauseLine e ++ chainLines e
    onlyLocal = descOf <+> text "can only describe a data type declared in this module"

-- | A message: the first line, then the lines below it.
lines' :: SDoc -> [SDoc] -> SDoc
lines' first rest = vcat (text "[Macrame]" <+> first : rest)

-- | The line under a message about a bug of the plugin.
bugNote :: SDoc
bugNote = nest 4 (text "This is a bug in Macrame; please report it.")

-- | A message of one line.
line :: SDoc -> SDoc
line s = lines' s []

turnOff :: WarningOption -> SDoc
turnOff w =
  nest 4 . text $
    "(turn off with -fplugin-opt=Macrame:" ++ switchName (NoWarn w) ++ ")"

limitHint :: LimitOption -> SDoc
limitHint l =
  text ("the limit is set with -fplugin-opt=Macrame:" ++ limitName l ++ "=<n>")

optionError :: OptionError -> SDoc
optionError e = case e of
  UnknownOption u ->
    text "Unknown option"
      <+> doubleQuotes (text u.option)
      <> text "; the options are"
      <+> listAnd (map text optionNames)
  MissingValue m ->
    text "The option"
      <+> text (limitName m.limit)
      <+> text "needs a value, as in"
      <+> text (limitName m.limit ++ "=" ++ show (limitValue defaultOptions m.limit))
  UnexpectedValue u ->
    text "The option"
      <+> text (switchName u.switch)
      <+> text "takes no value, but is given"
      <+> doubleQuotes (text u.value)
  NotAPositiveNumber b ->
    text "The option"
      <+> text (limitName b.limit)
      <+> text "needs a positive whole number, not"
      <+> doubleQuotes (text b.value)
  Options.TooLarge b ->
    text "The value"
      <+> doubleQuotes (text b.value)
      <+> text "of option"
      <+> text (limitName b.limit)
      <+> text "is too large; the largest is"
      <+> text (show (maxBound :: Int))

-- Pieces of sentences

-- | The name of the built-in macro, quoted.
descOf :: SDoc
descOf = text "'descOf'"

-- | What descOf can't describe in a declaration.
unsupportedFeature :: UnsupportedFeature -> SDoc
unsupportedFeature f = case f of
  HasTypeParameters -> text "it has type parameters"
  DatatypeContext -> text "it has a datatype context"
  GadtSyntax -> text "it is declared in GADT syntax"
  ExistentialVariables c ->
    text "the constructor" <+> q c <+> text "has existential variables"
  ConstructorContext c -> text "the constructor" <+> q c <+> text "has a context"
  ConstructorIsOperator c -> text "the constructor" <+> q c <+> text "is an operator"
  NotDataDeclaration k -> text $ case k of
    TypeSynonym -> "it is a type synonym"
    ClassDeclaration -> "it is a class"
    TypeFamily -> "it is a type family"
    DataFamily -> "it is a data family"
    TypeDataDeclaration -> "it is a type data declaration"
    OtherDeclaration -> "it is not a data or newtype declaration"

-- | What the plugin made of a name, after "The plugin".
pluginAnswer :: RdrName -> Answer -> SDoc
pluginAnswer n a = case a of
  One g -> text "resolved" <+> q n <+> text "to" <+> global g
  Several c -> text "found" <+> q n <+> text "ambiguous" <+> parens (alternatives c)

-- | What GHC made of a name, after "GHC".
ghcAnswer :: GhcAnswer -> SDoc
ghcAnswer a = case a of
  GhcFound (One g) -> text "resolves it to" <+> global g
  GhcFound (Several c) -> text "finds it ambiguous" <+> parens (alternatives c)
  GhcNotInScope -> text "finds it not in scope"

-- | The @found:@ part of a body of the wrong kind: the body, then its
-- kind. The text of an expression body is given; the others show as
-- their quotation.
bodyFound :: BodyKind -> String -> Shown
bodyFound k t = Shown . foundLine written $ bodyKind k
  where
    written = text $ case k of
      DeclarationsBody -> "[d| ... |]"
      TypeBody -> "[t| ... |]"
      ExpressionBody -> t

-- | The @found:@ part of a pattern of the wrong sort: the pattern, then
-- its form.
patternFound :: PatternKind -> Shown -> Shown
patternFound k t = Shown (foundLine (shown t) (patternKind k))

-- | The @found:@ part of a term of the wrong sort: the term, then what
-- it is.
termFound :: TermKind -> Shown -> Shown
termFound k t = Shown (foundLine (shown t) (termKind k))

-- | Every @found:@ text: the source in single quotes, then what it is.
foundLine :: SDoc -> SDoc -> SDoc
foundLine t k = quoted t <> comma <+> k

-- | Sorts for an @expected:@ line: @Expr, Var, Con or Str@.
sortsOr :: [Sort] -> Shown
sortsOr = Shown . listOr . map pprSort

-- | The @expected:@ line for the list of a generator.
anyList :: Shown
anyList = Shown (text "a list of any sort")

-- | The @expected:@ line after @:@ in the list of a generator.
listNotFresh :: Shown
listNotFresh = Shown (text "a list of any sort but [Local]")

-- | What a term of the wrong sort is, after its text.
termKind :: TermKind -> SDoc
termKind k = case k of
  ExpressionTerm -> text "an expression"
  TypeTerm -> text "a type"
  VariableTerm s -> text "a variable of sort" <+> shown s
  PlaceholderTerm s -> text "a placeholder of sort" <+> shown s
  UseTerm s -> text "a use of sort" <+> shown s
  MacroTerm s -> text "a macro of sort" <+> shown s
  UppercaseName -> text "an uppercase name"
  LowercaseName -> text "a lowercase name"
  OperatorName -> text "an operator"
  LocalBinderTerm -> text "a local binder of the body"
  UnboundName -> text "a name that the clause does not bind"

patternKind :: PatternKind -> SDoc
patternKind k = text $ case k of
  ListPattern -> "a list pattern"
  TuplePattern -> "a tuple pattern"
  UnitPattern -> "a unit pattern"
  AnnotatedPattern -> "an annotated pattern"
  ConstructorPattern -> "a constructor pattern"
  LiteralPattern -> "a literal pattern"
  QualifiedName -> "a qualified name"

bodyKind :: BodyKind -> SDoc
bodyKind k = text $ case k of
  ExpressionBody -> "an expression"
  DeclarationsBody -> "declarations"
  TypeBody -> "a type"

spreadForm :: SpreadForm -> SDoc
spreadForm f = text $ case f of
  LowerSpread -> "'spread'"
  UpperSpread -> "'Spread'"

keyword :: Keyword -> SDoc
keyword k = text $ case k of
  MacroWord -> "macro"
  ExpandWord -> "expand"

keywordUse :: KeywordUse -> SDoc
keywordUse u = text $ case u of
  Defined -> "defined"
  Bound -> "bound"
  Imported -> "named in an import list"
  NamedMacro -> "the name of a macro"

loopWord :: LoopWord -> SDoc
loopWord w = text $ case w of
  Each -> "each"
  Spread -> "spread"
  EachCon -> "Each"
  SpreadCon -> "Spread"

loopWordUse :: LoopWordUse -> SDoc
loopWordUse u = text $ case u of
  LoopBound -> "bound"
  LoopAsName -> "used as an ordinary name"
  LoopAsTag -> "used as a tag"
  LoopNamedMacro -> "the name of a macro"

-- | The message about a name that is not a macro.
unknownMacro :: RdrName -> UnknownReason -> SDoc
unknownMacro n r = case r of
  NotInScope AfterExpand ->
    line (q n <+> text "is not in scope; 'expand' needs the name of a macro")
  NotInScope (AtParameter a) ->
    line $
      text "The"
        <+> text (ordinal a.position)
        <+> text "argument of"
        <+> q a.macro
        <+> text "must be the name of a macro, but"
        <+> q n
        <+> text "is not in scope"
  NotInScope (AtSort s) ->
    line $
      q n
        <+> text "is not in scope; a macro of sort"
        <+> shown s
        <+> text "is needed here"
  NotAMacro -> line (q n <+> text "is not a macro: it has no 'macro' clauses")
  OnlyThroughSource ->
    line $
      q n
        <+> text "is a macro, but macros cannot be used through a {-# SOURCE #-} import"
  NoTable m ->
    line $
      q n
        <+> text "is a macro of module"
        <+> q m
        <> text ", but"
        <+> q m
        <+> text "has no macro table: it was compiled without the plugin,"
        <+> text "or without code generation in an earlier run of the compiler"
  SortUnreadable t -> unloadable imported t
  TypeNotInSource g -> notInSource imported g
  where
    imported = text "The signature of the imported macro" <+> q n

-- | The message about a signature problem. The name is the macro's.
signatureMessage :: RdrName -> SignatureProblem -> SDoc
signatureMessage m p = case p of
  NotASort t ->
    line $
      whose
        <+> text "uses"
        <+> q t
        <> text ", which is neither a sort nor a data or newtype declaration"
  HasForall -> line (whose <+> text "cannot have a 'forall'")
  MisplacedArrow ->
    line $
      text "In the signature of"
        <+> q m
        <> text ", '->' can only separate the parameters of a 'Macro (...)'"
  SignatureHasContext -> line (whose <+> text "cannot have a context")
  NotMacroForm -> line (whose <+> text "must have the form 'Macro (...)'")
  NotASortType t ->
    line (whose <+> text "uses the type" <+> shown t <> text ", which is not a sort")
  WrongKind t ->
    lines'
      (whose <+> text "uses the type" <+> shown t <> text ", which has the wrong kind")
      [ nest 4 $
          text "A sort has kind Type: 'Macro', '[]', tuples and ':::' need all"
            <+> text "their arguments, and 'Expr', 'Ty', 'Var', 'Con', 'Str',"
            <+> text "'Decls' and shapes take none."
      ]
  CyclicSynonym n ->
    line (whose <+> text "uses" <+> q n <> text ", a type synonym in a cycle")
  TooLarge ->
    line $
      whose
        <+> text "is too large to read: unfolding its type synonyms takes too many steps"
  Unloadable n -> unloadable whose n
  NotInSource g -> notInSource whose g
  where
    whose = text "The signature of" <+> q m

-- | A signature that names a type that could not be loaded. The words
-- before say whose signature.
unloadable :: SDoc -> RdrName -> SDoc
unloadable whose n =
  lines'
    (whose <+> text "names" <+> q n <> text ", which could not be loaded")
    [bugNote]

-- | A signature that names a type of the module being compiled that its
-- source does not declare. The words before say whose signature.
notInSource :: SDoc -> Global -> SDoc
notInSource whose g =
  lines'
    ( whose
        <+> text "names"
        <+> q g.name
        <+> text "of module"
        <+> q g.home
        <> text ", but the source of"
        <+> q g.home
        <+> text "does not declare"
        <+> q g.name
        <> text ": a Template Haskell splice or an expansion defines it"
    )
    [ nest 4 $
        text "Macros only see the names that the source of module"
          <+> q g.home
          <+> text "defines or imports."
    ]

shapeProblem :: ShapeProblem -> SDoc
shapeProblem s = case s of
  RecordSyntax -> text "uses record syntax"
  TypeParameters -> text "has type parameters"
  StrictnessMarks -> text "has strictness marks"
  HasContext -> text "has a context"
  GadtConstructor -> text "has a constructor in GADT syntax"
  ExistentialConstructor -> text "has a constructor with existential variables"
  OperatorConstructor -> text "has an operator constructor"
  FieldNotASort t ->
    text "has a field of type" <+> shown t <> text ", which is not a sort"
  FieldWrongKind t ->
    text "has a field of type" <+> shown t <> text ", which has the wrong kind"
  FieldCyclicSynonym n ->
    text "has a field whose type uses" <+> q n <> text ", a type synonym in a cycle"
  -- Not about it: see 'message'.
  FieldTooLarge -> empty
  ThroughSourceImport ->
    text
      "comes through a {-# SOURCE #-} import, which does not give its \
      \constructors"

place :: Place -> SDoc
place p = case p of
  InArgument a ->
    text "in the" <+> text (ordinal a.position) <+> text "argument of" <+> q a.macro
  InClauseBody m -> text "in the body of a clause of" <+> q m
  InTerm -> text "in a term"
  ForName x -> text "for" <+> q x
  InGeneratorList -> text "in the list of a generator"
  InGeneratorTail -> text "after ':' in the list of a generator"
  InSpreadList -> text "in the list of a spread"
  InSpreadTail -> text "after ':' in the list of a spread"
  InNameExpressionOperand -> text "in an operand of a name expression"
  InFreshLocalsOperand -> text "in the operand of 'freshLocals'"
  InPattern -> text "in a pattern"
  InResult m -> text "in the result of" <+> q m
  PassedByName f -> text "in the macro" <+> q f <> text ", passed by name"

nameCase :: NameCase -> SDoc
nameCase c = text $ case c of
  Lowercase -> "a lowercase"
  Uppercase -> "an uppercase"

parameterKind :: ParameterKind -> SDoc
parameterKind k = text $ case k of
  HeadVariable -> "head variable"
  Placeholder -> "placeholder"
  LoopVariable -> "loop variable"

-- Helpers

-- | A name as written, in single quotes.
q :: (Outputable a) => a -> SDoc
q = quoted . ppr

quoted :: SDoc -> SDoc
quoted s = char '\'' <> s <> char '\''

shown :: Shown -> SDoc
shown (Shown s) = s

global :: Global -> SDoc
global g = ppr g.home <> char '.' <> ppr g.name

-- | The words for where a generating line stands.
linePlace :: GeneratingLine -> SDoc
linePlace g = case g of
  ModuleLine -> text "in module"
  QuotationLine -> text "in a [d| |] quotation in module"

alternatives :: Alternatives -> SDoc
alternatives a = listOr (map global (a.first : NonEmpty.toList a.others))

-- | @file:line:col@ of the start of a span.
position :: SrcSpan -> SDoc
position s = case s of
  RealSrcSpan r _ ->
    ftext (srcSpanFile r)
      <> colon
      <> int (srcSpanStartLine r)
      <> colon
      <> int (srcSpanStartCol r)
  UnhelpfulSpan _ -> ppr s

-- | Lines of positions and what is there, sorted by position.
positionLines :: [(SrcSpan, SDoc)] -> [SDoc]
positionLines ps =
  [ nest 2 (position s <> colon <+> what)
  | (s, what) <- sortBy (\a b -> leftmost_smallest (fst a) (fst b)) ps
  ]

-- | The quoted clause line of an expansion, if any.
clauseLine :: Expansion -> [SDoc]
clauseLine e = case e.line of
  Nothing -> []
  Just l -> [nest 4 (text l.text <> text "  (" <> position l.at <> char ')')]

-- | The expansion chain, innermost use first. See Note [Layout].
chainLines :: Expansion -> [SDoc]
chainLines e
  | n > 10 = map frame (take 5 frames) ++ [more] ++ map frame (drop (n - 5) frames)
  | otherwise = map frame frames
  where
    frames = e.inner ++ [e.use]
    n = length frames
    frame f =
      nest 2 $
        text "in the expansion of"
          <+> global f.macro
          <> text ", used at"
          <+> position f.at
    more = nest 2 (text "..." <+> count (n - 10) "more expansion" <+> text "...")

-- | @1 pattern@, @2 patterns@.
count :: Int -> String -> SDoc
count n word = int n <+> text (if n == 1 then word else word ++ "s")

-- | @first@ to @tenth@, then @11th@, @21st@ and so on.
ordinal :: Int -> String
ordinal n
  | n >= 1 && n <= 10 = small !! (n - 1)
  | n `mod` 100 `elem` [11, 12, 13] = show n ++ "th"
  | otherwise = show n ++ suffix (n `mod` 10)
  where
    small =
      [ "first",
        "second",
        "third",
        "fourth",
        "fifth",
        "sixth",
        "seventh",
        "eighth",
        "ninth",
        "tenth"
      ]
    suffix :: Int -> String
    suffix 1 = "st"
    suffix 2 = "nd"
    suffix 3 = "rd"
    suffix _ = "th"

-- | @a, b or c@.
listOr :: [SDoc] -> SDoc
listOr = listWith "or"

-- | @a, b and c@.
listAnd :: [SDoc] -> SDoc
listAnd = listWith "and"

listWith :: String -> [SDoc] -> SDoc
listWith conj xs = case reverse xs of
  [] -> empty
  [x] -> x
  l : before -> hsep (punctuate comma (reverse before)) <+> text conj <+> l
