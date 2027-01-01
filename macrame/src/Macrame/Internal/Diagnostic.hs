-- | The plugin's diagnostics, as data. The wording is in
-- "Macrame.Internal.Report".
--
-- See Note [Diagnostics].
module Macrame.Internal.Diagnostic
  ( -- * Diagnostics
    Diagnostic (..),
    location,

    -- * Levels
    Level (..),
    Control (..),
    level,
    isError,

    -- * Shared parts
    Expansion (..),
    Frame (..),
    ClauseLine (..),
    Global (..),
    Shown (..),
    Alternatives (..),
    Argument (..),
    PatternKind (..),
    TermKind (..),

    -- * Definitions
    MalformedMacroHead (..),
    HeadProblem (..),
    MalformedMacroBody (..),
    MacroArityMismatch (..),
    ArityProblem (..),
    ClausesDiffer (..),
    SignatureDiffers (..),
    ClauseArity (..),
    MixedMacroKinds (..),
    ClauseKind (..),
    BodyKind (..),
    DiscontiguousMacroClauses (..),
    MissingMacroSignature (..),
    MalformedSignature (..),
    SignatureProblem (..),
    MalformedNameBinding (..),
    BindingProblem (..),
    Cycle (..),
    BoundTwice (..),
    Binders (..),
    UppercaseString (..),
    ShowNotAtTop (..),
    UppercaseFreshList (..),
    MisusedFreshLocals (..),
    FreshLocalsMisuse (..),
    MalformedEach (..),
    EachProblem (..),
    MalformedSpread (..),
    SpreadForm (..),
    SpreadProblem (..),
    PatternSpreadProblem (..),
    FreshNameScope (..),
    ScopeProblem (..),

    -- * Definitions and uses
    ReservedName (..),
    ReservedUse (..),
    Keyword (..),
    KeywordUse (..),
    LoopWord (..),
    LoopWordUse (..),
    MalformedMetadata (..),
    MetadataProblem (..),
    MalformedShape (..),
    ShapeProblem (..),
    QuotationInMacro (..),
    QuotationProblem (..),
    MalformedExpand (..),
    UnknownMacro (..),
    UnknownReason (..),
    UnknownPlace (..),
    AmbiguousMacro (..),
    WrongNumberOfArguments (..),
    SortMismatch (..),
    SortProblem (..),
    Mismatch (..),
    Place (..),
    PassedMacroHasSortVariables (..),
    DeclsVariable (..),
    TwoSorts (..),
    SortAt (..),
    WrongFieldCount (..),
    AmbiguousSort (..),
    UnknownTag (..),
    TagReason (..),
    AmbiguousTag (..),
    ResolutionMismatch (..),
    ResolutionProblem (..),
    Unseen (..),
    Disagreement (..),
    Answer (..),
    GhcAnswer (..),

    -- * The type named after descOf
    Reported (..),
    reportedAt,
    UnknownType (..),
    UnknownTypeReason (..),
    AmbiguousType (..),
    NotLocalType (..),
    NotLocalReason (..),
    UnsupportedDeclaration (..),
    UnsupportedFeature (..),
    DeclarationKind (..),

    -- * Expansion
    NoMatchingMacroClause (..),
    ArgumentNotAName (..),
    NamePrefixMismatch (..),
    MalformedMacroName (..),
    NameProblem (..),
    NameCase (..),
    AmbiguousName (..),
    MacroNameCaptured (..),
    MacroCycle (..),
    MacroExpansionTooDeep (..),
    MacroExpansionTooLarge (..),
    SizeLimit (..),

    -- * Warnings
    IncompleteMacroClauses (..),
    Rest (..),
    UnusedMacroParameter (..),
    ParameterKind (..),
    UnusedMacroLocal (..),
    LocalBinder (..),
    GeneratedNameMismatch (..),
    GeneratingLine (..),
    MetadataOperatorInScope (..),
    OperatorSource (..),

    -- * Stand-ins
    SuspendedUseCompiled (..),
    Caught (..),

    -- * Options
    BadPluginOption (..),
  )
where

import Data.List.NonEmpty (NonEmpty)
import GHC.Driver.Flags (WarningFlag (..))
import GHC.Types.Name.Occurrence (OccName)
import GHC.Types.Name.Reader (RdrName)
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Unit.Module (ModuleName)
import GHC.Utils.Outputable (SDoc)
import Macrame.Internal.Options (OptionError, WarningOption (..))

{- Note [Diagnostics]

Diagnostic has one constructor per kind of problem the plugin reports.
Each constructor carries its own record (the payload), so no field
selector is partial. A payload type has the name of its constructor;
its own constructor is Mk<Name>, since both live in one module.

Where a problem has several reasons, the reason is a sum. If only some
reasons have a location, the location lives in the reason.

Terms, sorts and types are Shown (an SDoc) until the plugin has types
for them. SDoc has no Eq or Show, so neither have diagnostics: tests
check them by rendering them (golden files).

Names the user wrote are RdrNames. Names that GHC or the plugin
resolved are Globals.

What each diagnostic means is documented at its Diagnostic constructor.
A payload type has a doc only where that is not enough.
-}

-- | A problem the plugin reports. See Note [Diagnostics].
data Diagnostic
  = -- | A macro clause without an unqualified lowercase name after
    -- @macro@, or with a pattern a macro clause can't have.
    MalformedMacroHead MalformedMacroHead
  | -- | A macro clause with guards or several right-hand sides.
    MalformedMacroBody MalformedMacroBody
  | -- | Clauses of one macro with different numbers of patterns, or a
    -- signature with another number of parameters.
    MacroArityMismatch MacroArityMismatch
  | -- | Clauses of one macro with bodies of different kinds.
    MixedMacroKinds MixedMacroKinds
  | -- | The clauses of one name are not in one block.
    DiscontiguousMacroClauses DiscontiguousMacroClauses
  | -- | A macro without a signature in its module.
    MissingMacroSignature MissingMacroSignature
  | -- | A signature with a type that is neither a sort nor a @data@ or
    -- @newtype@, with a @forall@ or a context, with an arrow outside the
    -- top of a @Macro (...)@, or that is not a @Macro ...@. Also wrong
    -- kinds, a synonym in a cycle, synonyms too large to unfold, and a
    -- type the plugin can't read.
    MalformedSignature MalformedSignature
  | -- | A bad name binding: not @Placeholder = name expression@, cyclic,
    -- a name bound twice, an uppercase string placeholder or fresh list,
    -- or a misused @freshLocals@.
    MalformedNameBinding MalformedNameBinding
  | -- | A loop (@each@, @Each@) in the wrong place or of the wrong form.
    MalformedEach MalformedEach
  | -- | A @spread@ or @Spread@ in the wrong place.
    MalformedSpread MalformedSpread
  | -- | A fresh list, or a fresh name from one, used where it can't be.
    FreshNameScope FreshNameScope
  | -- | A reserved word (@macro@, @expand@, and in a clause @each@,
    -- @spread@, @Each@, @Spread@) used as a name.
    ReservedName ReservedName
  | -- | An operator chain that mixes @:\@@ with another operator, or a
    -- right side of @:\@@ that is not a tag.
    MalformedMetadata MalformedMetadata
  | -- | A @data@ or @newtype@ used as a shape that can't be one.
    MalformedShape MalformedShape
  | -- | A Template Haskell quotation in a body, other than a whole body
    -- @[d| ... |]@ or @[t| ... |]@, or in an argument of @expand@.
    QuotationInMacro QuotationInMacro
  | -- | @expand@ not applied to a name.
    MalformedExpand MalformedExpand
  | -- | A name where a macro is needed that is not one, or an imported
    -- macro whose signature the plugin can't read.
    UnknownMacro UnknownMacro
  | -- | A name where a macro is needed that refers to two macros.
    AmbiguousMacro AmbiguousMacro
  | -- | A use with the wrong number of arguments.
    WrongNumberOfArguments WrongNumberOfArguments
  | -- | A term that doesn't have the sort required of it.
    SortMismatch SortMismatch
  | -- | A use of a polymorphic macro where no argument fixes a sort
    -- variable.
    AmbiguousSort AmbiguousSort
  | -- | A tag that is not a data constructor in scope.
    UnknownTag UnknownTag
  | -- | A tag that refers to two constructors.
    AmbiguousTag AmbiguousTag
  | -- | A name the plugin resolved differently from GHC.
    ResolutionMismatch ResolutionMismatch
  | -- | The name after @descOf@ is not a type in scope.
    UnknownType UnknownType
  | -- | The name after @descOf@ refers to two types.
    AmbiguousType AmbiguousType
  | -- | The name after @descOf@ is a type of another module.
    NotLocalType NotLocalType
  | -- | The name after @descOf@ is a declaration it can't describe.
    UnsupportedDeclaration UnsupportedDeclaration
  | -- | No clause of a macro matches a use.
    NoMatchingMacroClause NoMatchingMacroClause
  | -- | A qualified name in a binding position or a name expression.
    ArgumentNotAName ArgumentNotAName
  | -- | @dropPrefix p e@ where @e@ doesn't start with @p@.
    NamePrefixMismatch NamePrefixMismatch
  | -- | A placeholder whose value is not a good name for its place.
    MalformedMacroName MalformedMacroName
  | -- | A name from a body, ambiguous where it was written, that lands
    -- as a reference in generated code.
    AmbiguousName AmbiguousName
  | -- | A name from a clause that lands inside the scope of a local
    -- variable with the same name.
    MacroNameCaptured MacroNameCaptured
  | -- | A use reached again, with the same arguments, while it is
    -- being expanded.
    MacroCycle MacroCycle
  | -- | Expansions nested deeper than the depth limit.
    MacroExpansionTooDeep MacroExpansionTooDeep
  | -- | An outermost use that causes too many expansions, or handles a
    -- term with too many syntax nodes.
    MacroExpansionTooLarge MacroExpansionTooLarge
  | -- | Warning: the clauses of a macro don't cover every argument its
    -- signature allows.
    IncompleteMacroClauses IncompleteMacroClauses
  | -- | Warning: a head variable, placeholder or loop variable not used
    -- in its clause.
    UnusedMacroParameter UnusedMacroParameter
  | -- | Warning: a local binder of a body that the body never uses.
    UnusedMacroLocal UnusedMacroLocal
  | -- | Warning: a name resolved in the module where it was written,
    -- while a use in the using module generates a top-level name with
    -- the same spelling.
    GeneratedNameMismatch GeneratedNameMismatch
  | -- | Warning: an operator @:\@@ in scope, which macros read as
    -- metadata.
    MetadataOperatorInScope MetadataOperatorInScope
  | -- | A stand-in for a use of a suspended macro survived a clean
    -- typecheck. A bug in Macrame.
    SuspendedUseCompiled SuspendedUseCompiled
  | -- | A bad @-fplugin-opt=Macrame:...@.
    BadPluginOption BadPluginOption

-- Shared parts

-- | Where an error during expansion happened: a chain of uses.
data Expansion = Expansion
  { -- | The line of a clause where it happened, if there is one: the
    -- failing use, when it is written in a clause. Nothing when it is
    -- written in the module.
    line :: Maybe ClauseLine,
    -- | The uses inside the expansion of 'use', innermost first.
    inner :: [Frame],
    -- | The use where the error is reported, written in the module
    -- being compiled.
    use :: Frame
  }

-- | A use of a macro.
data Frame = Frame {macro :: Global, at :: SrcSpan}

-- | A line quoted from a clause.
data ClauseLine = ClauseLine {text :: String, at :: SrcSpan}

-- | A resolved top-level name, shown as @Lib.checked@.
data Global = Global {home :: ModuleName, name :: OccName}

-- | A term, sort or type, already rendered.
newtype Shown = Shown SDoc

-- | What an ambiguous name could refer to: at least two things.
data Alternatives = Alternatives {first :: Global, others :: NonEmpty Global}

-- | An argument of a macro, counted from 1.
data Argument = Argument {macro :: RdrName, position :: Int}

-- | The form of a pattern, for a pattern of the wrong sort.
data PatternKind
  = ListPattern
  | TuplePattern
  | UnitPattern
  | AnnotatedPattern
  | ConstructorPattern
  | LiteralPattern
  | -- | A qualified uppercase name, like @M.T@.
    QualifiedName

-- | What a term of the wrong sort is, for its @found:@ line.
data TermKind
  = -- | Anything written in expression syntax.
    ExpressionTerm
  | -- | Anything written in type syntax.
    TypeTerm
  | -- | A head variable, with its sort.
    VariableTerm Shown
  | -- | A placeholder, with its sort.
    PlaceholderTerm Shown
  | -- | A use, with the sort of its result.
    UseTerm Shown
  | -- | A macro passed by name, with its sort.
    MacroTerm Shown
  | -- | A name that is not lowercase, where a lowercase one is needed.
    UppercaseName
  | -- | At @Con@: a name that is not uppercase.
    LowercaseName
  | -- | At @Var@ or @Con@: an operator.
    OperatorName
  | -- | A local binder of the body, at any sort but @Expr@.
    LocalBinderTerm
  | -- | A name the clause doesn't bind.
    UnboundName

-- Definitions

data MalformedMacroHead = MkMalformedMacroHead {at :: SrcSpan, problem :: HeadProblem}

-- | What is wrong with a clause head.
data HeadProblem
  = -- | No unqualified lowercase name after @macro@.
    NoMacroName
  | -- | A pattern that a macro clause can't have, like @!x@.
    PatternNotAllowed Shown

data MalformedMacroBody = MkMalformedMacroBody {at :: SrcSpan, macro :: RdrName}

data MacroArityMismatch = MkMacroArityMismatch {macro :: RdrName, problem :: ArityProblem}

-- | Which numbers of patterns or parameters disagree.
data ArityProblem
  = -- | Reported at the 'other' clause.
    ClausesDiffer ClausesDiffer
  | -- | Reported at the clause.
    SignatureDiffers SignatureDiffers

-- | The first clause and the first clause that differs from it.
data ClausesDiffer = MkClausesDiffer {first :: ClauseArity, other :: ClauseArity}

-- | A clause whose number of patterns differs from its signature.
data SignatureDiffers = MkSignatureDiffers
  { signature :: SrcSpan,
    parameters :: Int,
    clause :: ClauseArity
  }

-- | A clause and its number of patterns.
data ClauseArity = ClauseArity {at :: SrcSpan, patterns :: Int}

-- | Reported at the 'other' clause.
data MixedMacroKinds = MkMixedMacroKinds
  { macro :: RdrName,
    first :: ClauseKind,
    other :: ClauseKind
  }

-- | A clause and the kind of its body.
data ClauseKind = ClauseKind {at :: SrcSpan, kind :: BodyKind}

-- | The kind of a clause body.
data BodyKind = ExpressionBody | DeclarationsBody | TypeBody

-- | Reported at the clause 'apart' from the 'first' one.
data DiscontiguousMacroClauses = MkDiscontiguousMacroClauses
  { macro :: RdrName,
    first :: SrcSpan,
    apart :: SrcSpan
  }

data MissingMacroSignature = MkMissingMacroSignature {at :: SrcSpan, macro :: RdrName}

data MalformedSignature = MkMalformedSignature
  { at :: SrcSpan,
    macro :: RdrName,
    problem :: SignatureProblem
  }

-- | What is wrong with a signature.
data SignatureProblem
  = -- | A type that is neither a sort nor a @data@ or @newtype@.
    NotASort RdrName
  | HasForall
  | -- | An arrow outside the top of a @Macro (...)@.
    MisplacedArrow
  | -- | A context, as in @Eq a => Macro (a -> a)@.
    SignatureHasContext
  | -- | A signature that is not @Macro ...@.
    NotMacroForm
  | -- | A type (shown) that no sort can be, like a type literal or a
    -- promoted constructor.
    NotASortType Shown
  | -- | A type (shown) with the wrong kind, like @Macro Expr Expr@.
    WrongKind Shown
  | -- | A type synonym in a cycle.
    CyclicSynonym RdrName
  | -- | The signature's type synonyms take too many steps to unfold.
    TooLarge
  | -- | A type the plugin could not load. A bug in Macrame.
    Unloadable RdrName
  | -- | A type of the module being compiled that its source does not
    -- declare: a splice or an expansion defines it.
    NotInSource Global

newtype MalformedNameBinding = MkMalformedNameBinding {problem :: BindingProblem}

-- | What is wrong with a name binding.
data BindingProblem
  = -- | Neither @Placeholder = name expression@ nor a fresh list.
    NotANameBinding SrcSpan
  | Cycle Cycle
  | BoundTwice BoundTwice
  | -- | A string placeholder with an uppercase name.
    UppercaseString UppercaseString
  | -- | @show e@ below the top of a name binding.
    ShowNotAtTop ShowNotAtTop
  | -- | A fresh list with an uppercase name.
    UppercaseFreshList UppercaseFreshList
  | -- | @freshLocals@ used in a wrong way.
    MisusedFreshLocals MisusedFreshLocals

-- | Name bindings that depend on each other, or one that depends on
-- itself.
data Cycle = MkCycle {at :: SrcSpan, names :: NonEmpty RdrName}

-- | Reported at the 'second' binding.
data BoundTwice = MkBoundTwice
  { name :: RdrName,
    first :: SrcSpan,
    second :: SrcSpan,
    binders :: Binders
  }

-- | What binds a name twice: what the first binder is, and the
-- second.
data Binders = MkBinders {first :: ParameterKind, second :: ParameterKind}

-- | A string placeholder with an uppercase name.
data UppercaseString = MkUppercaseString {at :: SrcSpan, name :: RdrName}

-- | At that @show e@.
newtype ShowNotAtTop = MkShowNotAtTop {at :: SrcSpan}

-- | A fresh list with an uppercase name.
data UppercaseFreshList = MkUppercaseFreshList {at :: SrcSpan, name :: RdrName}

-- | At the part that is wrong.
data MisusedFreshLocals = MkMisusedFreshLocals
  { at :: SrcSpan,
    misuse :: FreshLocalsMisuse
  }

-- | What is wrong with a @freshLocals@.
data FreshLocalsMisuse
  = -- | Below the top of a binding.
    FreshNotAtTop
  | -- | At the top, but not applied to exactly one operand.
    FreshNotOneOperand
  | -- | The operand is not a head variable or a loop variable.
    FreshOperandNotAVariable

data MalformedEach = MkMalformedEach {at :: SrcSpan, problem :: EachProblem}

-- | What is wrong with a loop.
data EachProblem
  = -- | @each@ not in front of a list comprehension or a prefix
    -- equation.
    EachNotInFront
  | -- | A loop that stands as a line of a declaration body and doesn't
    -- produce signatures.
    LoopLineNotSignature
  | -- | @Each@ not the outermost word of a case alternative's pattern.
    EachNotOutermost
  | -- | A qualifier that is neither a generator nor a @let@ of name
    -- bindings.
    BadLoopQualifier
  | -- | A generator pattern that can fail.
    FallibleGenerator Shown
  | -- | A repeated equation or alternative with several guarded
    -- right-hand sides.
    GuardedRepetition
  | -- | @Each p1 p2 ...@ with @p1@ not a constructor.
    EachPatternNotOne
  | -- | An equation or alternative loop without @|@.
    NoQualifier

-- | A @spread@ or @Spread@ where it can't be.
data MalformedSpread = MkMalformedSpread {at :: SrcSpan, problem :: SpreadProblem}

-- | @spread@ or @Spread@.
data SpreadForm = LowerSpread | UpperSpread

-- | What is wrong with a @spread@ or @Spread@. See Note [Spreads] in
-- "Macrame.Internal.Reader".
data SpreadProblem
  = -- | In a position that takes no spread.
    Misplaced SpreadForm
  | -- | In a form that takes no spread.
    InOtherForm
  | -- | In parentheses where they are not list syntax.
    InParentheses
  | -- | A part of a tuple or tag read as a structure.
    InStructure
  | -- | Its field has a strictness mark or an UNPACK or NOUNPACK pragma.
    MarkedField SpreadForm
  | -- | A direct argument of @expand@.
    InExpand SpreadForm
  | -- | In a pattern.
    SpreadInPattern PatternSpreadProblem

-- | What is wrong with a @Spread@ in a pattern. See Note [Spread in
-- patterns] in "Macrame.Internal.PatternSpread".
data PatternSpreadProblem
  = -- | Not an argument of a constructor in prefix form.
    NotConstructorArgument
  | -- | The operand is not an unqualified name.
    OperandNotAName
  | -- | In a pattern binding that defines names of the using module.
    InDefinition
  | -- | Inside arrow notation, a splice or a pattern synonym.
    InHiddenForm
  | -- | In the pattern of a generator of a loop.
    InGenerator

-- | A fresh list, or a fresh name from one, used where it can't be.
data FreshNameScope = MkFreshNameScope
  { at :: SrcSpan,
    -- | The fresh list, or the loop variable for 'LocalInSkippedForm'.
    name :: RdrName,
    problem :: ScopeProblem
  }

-- | What is wrong with the use.
data ScopeProblem
  = -- | The operand of a second @Spread@: where the operand of the first
    -- one is.
    SpreadTwice SrcSpan
  | -- | No @Spread@ binds the list.
    NoSpread
  | -- | Outside the scope of the pattern: where the operand of the
    -- @Spread@ is.
    ReadOutsideScope SrcSpan
  | -- | In a qualifier of the loop that repeats the @Spread@: where the
    -- operand of the @Spread@ is.
    ReadInOwnQualifier SrcSpan
  | -- | Inside arrow notation, a splice or a pattern synonym.
    ReadInSkippedForm
  | -- | A loop variable that holds a fresh name, inside arrow notation
    -- or a splice.
    LocalInSkippedForm

-- Definitions and uses

data ReservedName = MkReservedName {at :: SrcSpan, use :: ReservedUse}

-- | What a reserved word was used for. Only valid pairs of word and
-- use can be built.
data ReservedUse
  = KeywordMisused Keyword KeywordUse
  | -- | @macro@ used as an ordinary name.
    MacroAsOrdinaryName
  | -- | In a macro clause.
    LoopWordMisused LoopWord LoopWordUse

-- | @macro@ or @expand@.
data Keyword = MacroWord | ExpandWord

-- | How @macro@ or @expand@ was misused.
data KeywordUse
  = Defined
  | Bound
  | -- | Named in an import list.
    Imported
  | -- | Given as the name of a macro.
    NamedMacro

-- | @each@, @spread@, @Each@ or @Spread@.
data LoopWord = Each | Spread | EachCon | SpreadCon

-- | How a loop word was misused in a macro clause.
data LoopWordUse
  = -- | Bound as a variable or placeholder.
    LoopBound
  | -- | Used as an ordinary name.
    LoopAsName
  | LoopAsTag
  | -- | Given as the name of a macro.
    LoopNamedMacro

data MalformedMetadata = MkMalformedMetadata {at :: SrcSpan, problem :: MetadataProblem}

-- | What is wrong with a use of @:\@@.
data MetadataProblem
  = -- | @:\@@ mixed with this operator in one chain.
    MixedOperator RdrName
  | -- | The right side of @:\@@ is not a tag.
    NotATag

data MalformedShape = MkMalformedShape
  { at :: SrcSpan,
    shape :: RdrName,
    problem :: ShapeProblem
  }

-- | Why a type can't be a shape.
data ShapeProblem
  = RecordSyntax
  | TypeParameters
  | StrictnessMarks
  | HasContext
  | GadtConstructor
  | ExistentialConstructor
  | OperatorConstructor
  | -- | A field whose type (shown) is not a sort.
    FieldNotASort Shown
  | -- | Only an abstract type is in scope, through a @{-# SOURCE #-}@
    -- import.
    ThroughSourceImport
  | -- | A field whose type (shown) has the wrong kind.
    FieldWrongKind Shown
  | -- | A field whose type uses a type synonym in a cycle.
    FieldCyclicSynonym RdrName
  | -- | The synonyms of a field take too many steps to unfold.
    FieldTooLarge

data QuotationInMacro = MkQuotationInMacro {at :: SrcSpan, problem :: QuotationProblem}

-- | Where a quotation is not allowed.
data QuotationProblem
  = -- | A quotation that is not the whole body.
    QuotationNotWholeBody
  | -- | A quotation as an argument of @expand@.
    QuotationInExpand

newtype MalformedExpand = MkMalformedExpand {at :: SrcSpan}

data UnknownMacro = MkUnknownMacro
  { at :: SrcSpan,
    name :: RdrName,
    reason :: UnknownReason
  }

-- | Why a name is not a macro.
data UnknownReason
  = NotInScope UnknownPlace
  | -- | A value without @macro@ clauses.
    NotAMacro
  | -- | A macro that reaches the module only through
    -- @{-# SOURCE #-}@ imports.
    OnlyThroughSource
  | -- | A macro of a module that has no macro table: compiled without
    -- the plugin, or without code generation in an earlier run.
    NoTable ModuleName
  | -- | An imported macro whose signature names a type that could not
    -- be loaded. A bug in Macrame.
    SortUnreadable RdrName
  | -- | An imported macro whose signature names a type of the module
    -- being compiled that its source does not declare.
    TypeNotInSource Global

-- | Where a name not in scope was written.
data UnknownPlace
  = AfterExpand
  | -- | As an argument of sort @Macro (...)@.
    AtParameter Argument
  | -- | Anywhere else a macro of this sort (shown) is needed: a part of
    -- an argument, a body, a field.
    AtSort Shown

data AmbiguousMacro = MkAmbiguousMacro
  { at :: SrcSpan,
    name :: RdrName,
    candidates :: Alternatives
  }

data WrongNumberOfArguments = MkWrongNumberOfArguments
  { at :: SrcSpan,
    macro :: RdrName,
    -- | How many the macro takes.
    arity :: Int,
    given :: Int
  }

newtype SortMismatch = MkSortMismatch {problem :: SortProblem}

-- | What is wrong with sorts.
data SortProblem
  = Mismatch Mismatch
  | -- | A macro passed by name that has sort variables.
    PassedMacroHasSortVariables PassedMacroHasSortVariables
  | -- | A term that would make a sort variable @Decls@.
    DeclsVariable DeclsVariable
  | -- | @Decls@ anywhere but as the result of a signature.
    DeclsNotAResult SrcSpan
  | -- | The positions of a repeated variable have different sorts.
    TwoSorts TwoSorts
  | -- | In a pattern @(p :: t)@, a @t@ that is not a lowercase variable
    -- or @_@. At @t@.
    AnnotationNotAVariable SrcSpan
  | -- | A tag with more or fewer fields than its type declares.
    WrongFieldCount WrongFieldCount

-- | A term of the wrong sort.
data Mismatch = MkMismatch
  { at :: SrcSpan,
    place :: Place,
    expected :: Shown,
    -- | The term and its sort, like @xs, an expression@.
    found :: Shown
  }

-- | Where a term of the wrong sort is.
data Place
  = InArgument Argument
  | -- | In the body of a clause of this macro.
    InClauseBody RdrName
  | InTerm
  | -- | For this variable.
    ForName RdrName
  | InGeneratorList
  | -- | After @:@ in the list of a generator.
    InGeneratorTail
  | InSpreadList
  | -- | After @:@ in the list of a spread.
    InSpreadTail
  | InNameExpressionOperand
  | InFreshLocalsOperand
  | InPattern
  | -- | In the result of this macro.
    InResult RdrName
  | -- | This macro, passed by name.
    PassedByName RdrName

-- | A macro with sort variables, passed by name.
data PassedMacroHasSortVariables = MkPassedMacroHasSortVariables
  { at :: SrcSpan,
    name :: RdrName
  }

-- | At the term that fixes the variable.
data DeclsVariable = MkDeclsVariable
  { at :: SrcSpan,
    -- | The term, as written.
    term :: Shown,
    -- | The macro used.
    macro :: RdrName,
    variable :: RdrName
  }

-- | Reported at the 'second' position.
data TwoSorts = MkTwoSorts {name :: RdrName, first :: SortAt, second :: SortAt}

-- | A position of a variable and its sort there.
data SortAt = SortAt {at :: SrcSpan, sort :: Shown}

-- | Reported at the tag.
data WrongFieldCount = MkWrongFieldCount
  { at :: SrcSpan,
    tag :: RdrName,
    -- | How many fields the tag's type declares.
    declared :: Int,
    -- | How many fields the tag is given.
    given :: Int
  }

data AmbiguousSort = MkAmbiguousSort
  { at :: SrcSpan,
    macro :: RdrName,
    -- | The sort variable.
    variable :: RdrName
  }

-- | A name after @:\@@ that is not a usable tag.
data UnknownTag = MkUnknownTag {at :: SrcSpan, tag :: RdrName, reason :: TagReason}

-- | Why a name can't be a tag.
data TagReason
  = -- | No data constructor of that name is in scope.
    TagNotFound
  | -- | A pattern synonym, not a data constructor.
    TagPatternSynonym
  | -- | A constructor of a data family instance.
    TagFamilyInstance

data AmbiguousTag = MkAmbiguousTag
  { at :: SrcSpan,
    tag :: RdrName,
    candidates :: Alternatives
  }

data ResolutionMismatch = MkResolutionMismatch
  { at :: SrcSpan,
    name :: RdrName,
    -- | The module being compiled.
    inModule :: ModuleName,
    problem :: ResolutionProblem
  }

-- | How the plugin's answer and GHC's differ.
data ResolutionProblem
  = -- | Any other difference. A bug in the resolver.
    Disagreement Disagreement
  | -- | The plugin found nothing, GHC found one thing. Code the plugin
    -- can't see defines it.
    UnseenDefinition Unseen
  | -- | GHC finds the name ambiguous between these, and they include
    -- all the plugin found.
    UnseenCandidates Alternatives
  | -- | The plugin found the name ambiguous between these, and nothing
    -- reported it: GHC's group saw fewer candidates than the plugin's
    -- segment.
    UnreportedAmbiguity Alternatives

-- | Whether a line of the module generates a name the plugin did not
-- see.
data Unseen
  = -- | The use at this location generates it.
    GeneratedAt SrcSpan
  | -- | Something else: a splice, or another plugin.
    NotGenerated

-- | Both answers. The plugin found something.
data Disagreement = MkDisagreement {plugin :: Answer, ghc :: GhcAnswer}

-- | What a name refers to, when something was found.
data Answer = One Global | Several Alternatives

-- | What GHC made of a name.
data GhcAnswer = GhcFound Answer | GhcNotInScope

-- The type named after descOf. All four are at the type name, at a use
-- or in a clause of the module, or during expansion, with the chain.

-- | Where an error about the type named after descOf is reported.
data Reported
  = -- | At the name, written as the argument at a use or in a clause.
    AtName SrcSpan
  | -- | During expansion, with the chain: the name arrived through a
    -- variable, was built, is the result of a use, or was written in
    -- another module.
    InExpansion Expansion

-- | The name after descOf is not a type in scope.
data UnknownType = MkUnknownType
  { reported :: Reported,
    name :: RdrName,
    reason :: UnknownTypeReason
  }

-- | Why the type is not in scope.
data UnknownTypeReason
  = -- | Not declared anywhere the plugin sees.
    NotDeclared
  | -- | Declared after a top-level splice that the name stands before.
    DeclaredAfterSplice
  | -- | Not in the source: the use at this location generates it.
    GeneratedByMacro SrcSpan

-- | The name after descOf refers to two types.
data AmbiguousType = MkAmbiguousType
  { reported :: Reported,
    name :: RdrName,
    candidates :: Alternatives
  }

-- | The name after descOf is not a type of this module.
data NotLocalType = MkNotLocalType
  { reported :: Reported,
    name :: RdrName,
    reason :: NotLocalReason
  }

-- | Why the type is not one of this module.
data NotLocalReason
  = -- | Imported here, declared in that module.
    ImportedType Global
  | -- | Written in a clause of that module, or in an argument one of its
    -- clauses passes. Only during expansion: it is never looked up.
    WrittenElsewhere ModuleName

-- | The name after descOf is a declaration it can't describe, with the
-- declaration's place.
data UnsupportedDeclaration = MkUnsupportedDeclaration
  { reported :: Reported,
    name :: RdrName,
    -- | The declaration.
    declaredAt :: SrcSpan,
    feature :: UnsupportedFeature
  }

-- | What descOf can't describe in a declaration.
data UnsupportedFeature
  = HasTypeParameters
  | DatatypeContext
  | GadtSyntax
  | -- | This constructor has existential variables.
    ExistentialVariables RdrName
  | -- | This constructor has a context.
    ConstructorContext RdrName
  | -- | This constructor is an operator.
    ConstructorIsOperator RdrName
  | -- | Not a @data@ or @newtype@ declaration.
    NotDataDeclaration DeclarationKind

-- | A declaration that is not a @data@ or @newtype@.
data DeclarationKind
  = TypeSynonym
  | ClassDeclaration
  | TypeFamily
  | DataFamily
  | TypeDataDeclaration
  | -- | Anything else: an associated type, a constructor of a
    -- @type data@.
    OtherDeclaration

-- Expansion

data NoMatchingMacroClause = MkNoMatchingMacroClause
  { expansion :: Expansion,
    macro :: Global
  }

data ArgumentNotAName = MkArgumentNotAName {expansion :: Expansion, name :: RdrName}

data NamePrefixMismatch = MkNamePrefixMismatch
  { expansion :: Expansion,
    name :: String,
    prefix :: String
  }

data MalformedMacroName = MkMalformedMacroName
  { expansion :: Expansion,
    placeholder :: RdrName,
    -- | What the placeholder gives.
    value :: String,
    problem :: NameProblem
  }

-- | Why a placeholder's value is not a good name.
data NameProblem
  = NotAValidName
  | -- | The value has the wrong case for its place.
    WrongCase NameCase
  | -- | A reserved word, @macro@ or @expand@.
    ReservedWord

-- | The case a name must have.
data NameCase = Lowercase | Uppercase

data AmbiguousName = MkAmbiguousName
  { expansion :: Expansion,
    name :: RdrName,
    -- | Where the name was written.
    inModule :: ModuleName,
    candidates :: Alternatives
  }

data MacroNameCaptured = MkMacroNameCaptured
  { expansion :: Expansion,
    name :: RdrName,
    -- | Where the local variable is bound.
    binder :: SrcSpan
  }

data MacroCycle = MkMacroCycle {expansion :: Expansion, macro :: Global}

data MacroExpansionTooDeep = MkMacroExpansionTooDeep
  { expansion :: Expansion,
    limit :: Int
  }

data MacroExpansionTooLarge = MkMacroExpansionTooLarge
  { expansion :: Expansion,
    -- | The macro of the outermost use: the limits are for it. The
    -- error is reported at 'expansion', which can be a use in its
    -- arguments.
    macro :: Global,
    limit :: SizeLimit
  }

-- | A size limit that was passed.
data SizeLimit = TooManyExpansions Int | TooManyNodes Int

-- Warnings

data IncompleteMacroClauses = MkIncompleteMacroClauses
  { at :: SrcSpan,
    macro :: RdrName,
    -- | Argument lists that no clause matches, at most 4.
    missing :: NonEmpty Shown,
    -- | Whether 'missing' was cut.
    rest :: Rest
  }

-- | Whether a list of a message, like the @missing@ list of
-- 'IncompleteMacroClauses', was cut.
data Rest = AllShown | MoreNotShown
  deriving (Eq, Show)

data UnusedMacroParameter = MkUnusedMacroParameter
  { at :: SrcSpan,
    name :: RdrName,
    kind :: ParameterKind
  }

-- | What kind of parameter is unused.
data ParameterKind = HeadVariable | Placeholder | LoopVariable

data UnusedMacroLocal = MkUnusedMacroLocal
  { at :: SrcSpan,
    name :: RdrName,
    macro :: RdrName,
    binder :: LocalBinder
  }

-- | How a local was bound. GHC uses a different flag for each.
data LocalBinder
  = -- | By a pattern.
    PatternBinder
  | -- | By @let@ or @where@.
    LetBinder

data GeneratedNameMismatch = MkGeneratedNameMismatch
  { at :: SrcSpan,
    name :: RdrName,
    resolvedTo :: Global,
    -- | The use that generates the name.
    generatedAt :: SrcSpan,
    -- | Where the generating line is.
    generatedIn :: GeneratingLine,
    -- | The module being compiled.
    inModule :: ModuleName,
    -- | The module where the name was written.
    writtenIn :: ModuleName
  }

-- | Where a line that generates a name stands.
data GeneratingLine
  = -- | At the top level of the module.
    ModuleLine
  | -- | In a [d| |] quotation.
    QuotationLine

data MetadataOperatorInScope = MkMetadataOperatorInScope
  { at :: SrcSpan,
    source :: OperatorSource
  }

-- | Where the operator @:\@@ comes from.
data OperatorSource = DefinedIn ModuleName | ImportedFrom ModuleName

-- Stand-ins

-- | Where the use is.
data SuspendedUseCompiled = MkSuspendedUseCompiled
  { at :: SrcSpan,
    -- | Which hook found it: it picks the message.
    caught :: Caught
  }

-- | Where the plugin found the stand-in.
data Caught
  = -- | In the module GHC typechecked.
    AfterTypechecking
  | -- | In a splice GHC was about to run.
    BeforeSplice

-- Options

-- | Reported at line 1, column 1 of the module.
data BadPluginOption = MkBadPluginOption {at :: SrcSpan, problem :: OptionError}

-- Locations and levels

-- | Where a Reported points: the name, or the use the chain ends at.
reportedAt :: Reported -> SrcSpan
reportedAt r = case r of
  AtName s -> s
  InExpansion e -> e.use.at

-- | Where a diagnostic is reported.
location :: Diagnostic -> SrcSpan
location d = case d of
  MalformedMacroHead p -> p.at
  MalformedMacroBody p -> p.at
  MacroArityMismatch p -> case p.problem of
    ClausesDiffer c -> c.other.at
    SignatureDiffers s -> s.clause.at
  MixedMacroKinds p -> p.other.at
  DiscontiguousMacroClauses p -> p.apart
  MissingMacroSignature p -> p.at
  MalformedSignature p -> p.at
  MalformedNameBinding p -> case p.problem of
    NotANameBinding s -> s
    Cycle c -> c.at
    BoundTwice b -> b.second
    UppercaseString u -> u.at
    ShowNotAtTop s -> s.at
    UppercaseFreshList u -> u.at
    MisusedFreshLocals m -> m.at
  MalformedEach p -> p.at
  MalformedSpread p -> p.at
  FreshNameScope p -> p.at
  ReservedName p -> p.at
  MalformedMetadata p -> p.at
  MalformedShape p -> p.at
  QuotationInMacro p -> p.at
  MalformedExpand p -> p.at
  UnknownMacro p -> p.at
  AmbiguousMacro p -> p.at
  WrongNumberOfArguments p -> p.at
  SortMismatch p -> case p.problem of
    Mismatch m -> m.at
    PassedMacroHasSortVariables v -> v.at
    DeclsVariable v -> v.at
    DeclsNotAResult s -> s
    TwoSorts t -> t.second.at
    AnnotationNotAVariable s -> s
    WrongFieldCount w -> w.at
  AmbiguousSort p -> p.at
  UnknownTag p -> p.at
  AmbiguousTag p -> p.at
  ResolutionMismatch p -> p.at
  UnknownType p -> reportedAt p.reported
  AmbiguousType p -> reportedAt p.reported
  NotLocalType p -> reportedAt p.reported
  UnsupportedDeclaration p -> reportedAt p.reported
  NoMatchingMacroClause p -> p.expansion.use.at
  ArgumentNotAName p -> p.expansion.use.at
  NamePrefixMismatch p -> p.expansion.use.at
  MalformedMacroName p -> p.expansion.use.at
  AmbiguousName p -> p.expansion.use.at
  MacroNameCaptured p -> p.expansion.use.at
  MacroCycle p -> p.expansion.use.at
  MacroExpansionTooDeep p -> p.expansion.use.at
  MacroExpansionTooLarge p -> p.expansion.use.at
  IncompleteMacroClauses p -> p.at
  UnusedMacroParameter p -> p.at
  UnusedMacroLocal p -> p.at
  GeneratedNameMismatch p -> p.at
  MetadataOperatorInScope p -> p.at
  SuspendedUseCompiled p -> p.at
  BadPluginOption p -> p.at

-- | How bad a diagnostic is.
data Level = Error | Warning Control

-- | What turns a warning on or off.
data Control
  = -- | A GHC warning flag, like @-Wunused-matches@.
    ByFlag WarningFlag
  | -- | An option of the plugin, for warnings with no fitting GHC flag.
    ByOption WarningOption

-- | Whether a diagnostic is an error.
isError :: Diagnostic -> Bool
isError d = case level d of
  Error -> True
  Warning _ -> False

-- | The level of a diagnostic. Warnings use the GHC flag GHC would use
-- for the same problem in ordinary code.
level :: Diagnostic -> Level
level d = case d of
  IncompleteMacroClauses _ -> Warning (ByFlag Opt_WarnIncompletePatterns)
  UnusedMacroParameter _ -> Warning (ByFlag Opt_WarnUnusedMatches)
  UnusedMacroLocal p -> case p.binder of
    PatternBinder -> Warning (ByFlag Opt_WarnUnusedMatches)
    LetBinder -> Warning (ByFlag Opt_WarnUnusedLocalBinds)
  GeneratedNameMismatch _ -> Warning (ByOption WarnGeneratedNameMismatch)
  MetadataOperatorInScope _ -> Warning (ByOption WarnMetadataOperator)
  MalformedMacroHead _ -> Error
  MalformedMacroBody _ -> Error
  MacroArityMismatch _ -> Error
  MixedMacroKinds _ -> Error
  DiscontiguousMacroClauses _ -> Error
  MissingMacroSignature _ -> Error
  MalformedSignature _ -> Error
  MalformedNameBinding _ -> Error
  MalformedEach _ -> Error
  MalformedSpread _ -> Error
  FreshNameScope _ -> Error
  ReservedName _ -> Error
  MalformedMetadata _ -> Error
  MalformedShape _ -> Error
  QuotationInMacro _ -> Error
  MalformedExpand _ -> Error
  UnknownMacro _ -> Error
  AmbiguousMacro _ -> Error
  WrongNumberOfArguments _ -> Error
  SortMismatch _ -> Error
  AmbiguousSort _ -> Error
  UnknownTag _ -> Error
  AmbiguousTag _ -> Error
  ResolutionMismatch _ -> Error
  UnknownType _ -> Error
  AmbiguousType _ -> Error
  NotLocalType _ -> Error
  UnsupportedDeclaration _ -> Error
  NoMatchingMacroClause _ -> Error
  ArgumentNotAName _ -> Error
  NamePrefixMismatch _ -> Error
  MalformedMacroName _ -> Error
  AmbiguousName _ -> Error
  MacroNameCaptured _ -> Error
  MacroCycle _ -> Error
  MacroExpansionTooDeep _ -> Error
  MacroExpansionTooLarge _ -> Error
  SuspendedUseCompiled _ -> Error
  BadPluginOption _ -> Error
