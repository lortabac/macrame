{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MonoLocalBinds #-}

-- | Terms: the syntax a macro handles, as values. Pure.
--
-- See Note [Terms].
module Macrame.Internal.Term
  ( -- * Terms
    Term (..),
    Node (..),
    Identifier (..),
    IdentSource (..),
    Meaning (..),
    NameAnswers (..),
    Written (..),
    ClauseRef (..),
    Landing (..),
    identifierWith,
    withMeaning,
    Literal (..),
    LiteralValue (..),
    Sign (..),
    isNegative,
    Piece (..),
    TagRef (..),
    Use (..),
    useWithMacro,
    useWithArguments,
    WrittenAs (..),
    Bound (..),
    Sorted (..),

    -- * Loops
    Loop (..),
    Qualifier (..),
    LoopSyntax (..),
    RepeatedSyntax (..),

    -- * Patterns
    Pattern (..),
    Form (..),
    Annotation (..),
    PiecePattern (..),
    Variable (..),
    spelling,

    -- * Opaque code
    Code,
    Syntax (..),
    Hole (..),
    SiteKind (..),
    LoopForm (..),
    Elements (..),
    code,
    relocateCode,
    resolveCode,
    withSyntax,
    withHoles,
    placeholder,
    placeholderIndex,

    -- * Places
    SourcePlace (..),
    sourcePlace,

    -- * Operations
    traverseParts,
    subterms,
    identical,
    sameName,
    sameLiteral,
    size,
    erase,
    tagsIn,
    referents,
    pprTerm,
    pprPattern,

    -- * Internal
    noSyntaxInside,
    atomicExpr,
    atomicType,
  )
where

import Data.Char (isDigit)
import Data.Data (Data, gmapQ, gmapT)
import Data.Foldable (toList)
import Data.Functor.Const (Const (..))
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Data.FastString (FastString, LexicalFastString (..), fsLit)
import GHC.Data.Strict qualified as Strict
import GHC.Hs
  ( ExprLStmt,
    GhcPs,
    HsExpr (..),
    HsOverLit (..),
    HsType (..),
    LHsBind,
    LHsDecl,
    LHsExpr,
    LHsType,
    LMatch,
    LSig,
    OverLitVal (..),
    Pat,
  )
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Records (HasField (..))
import GHC.Types.Name.Occurrence (NameSpace, mkOccNameFS, occNameFS, occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SourceText (FractionalLit (..), IntegralLit (..))
import GHC.Types.SrcLoc
  ( BufSpan,
    GenLocated (..),
    RealSrcSpan,
    SrcSpan (..),
    getBufSpan,
    unLoc,
  )
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable
  ( SDoc,
    brackets,
    char,
    comma,
    defaultSDocContext,
    empty,
    equals,
    ftext,
    hsep,
    parens,
    ppr,
    pprPrefixOcc,
    punctuate,
    semi,
    showSDocOneLine,
    text,
    (<+>),
    (<>),
  )
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.NameBinding (NameBindings)
import Macrame.Internal.Regroup (isApart, withoutApart)
import Macrame.Internal.Scope (Entity, Resolution)
import Macrame.Internal.Sort (Result, Sort)
import Prelude hiding ((<>))

{- Note [Terms]

A term is a piece of syntax a macro handles, as a value: GHC syntax is
read into terms, and terms are written back as GHC syntax.

Reading is neutral: [a, b] is a List and C a b an App, as an expression
or as a type.

Metadata is a field of every term, not a node around it. So
(x :@ A) :@ B and x :@ A :@ B are the same value, and the metadata of
a list belongs to the list. The writers drop it: that is erasure.

Code is GHC's tree for anything else: a lambda, a case, other
operators. Inside it, each use of expand, each :@ chain and each
head variable (a site) is read as a term and kept in a list of
holes. In the tree, the site becomes a placeholder: a name spelled
Hole%<n>, n its place in the list. The writer fills each placeholder
by where it stands: an expression, a type or a name.

Hole%<n> can't be written in source (% is not an identifier
character) and isn't a fresh name (those start with _: see
Note [Hygiene] in "Macrame.Internal.Hygiene"). If one leaked, GHC
would reject it as an unbound constructor.

Identifiers keep the name as written. The writers remake its namespace
from its spelling and where it goes.

Variables: in a clause body, a variable bound by the head, or a
placeholder of the where part, is a Bound where a part goes (in a list,
a tuple, an application, an argument of expand), and a hole where it
stands in opaque code. A Bound is never written: it must be replaced
first.

A : chain is a List when its last tail is a list. When the last tail
could have a list sort (a Bound or a use) it is a ConsChain: elements
and that tail. Any other : chain is opaque.

Sites: each hole says what kind of place it was in (SiteKind):

- an expression or a type: a use, a :@ chain, or a head variable;
- the operator of an application, a section or a type operator;
- a pattern variable;
- any other name: a binder, a signature, a constructor, a field label,
  a type variable binder, INLINE and fixity names, a name quote 'x.
  One name can give several sites: f = ... has fun_id and the match's
  name, and a signature adds one more;
- a naked line of a declaration quotation (not $(..)) that is a use,
  wherever such a quotation is met.

A name site is lowercase or uppercase as its spelling says: the
parser picks the case of each position, so the spelling is enough.

Declaration code: the body of a [d| |] quotation is always opaque code
over its declarations, with holes like any other code.

Spreads: in a clause, spread xs where a sequence goes (an argument, an
element of a list, a part of a tuple) reads as Spreading. In opaque
code the spread is a site of kind SpreadSite, and the placeholder takes
the place of the element. Expansion puts the elements of the list in
its place: see Note [Spreads] in "Macrame.Internal.Reader". Spread xs as
an argument of a constructor pattern is a spread site too: its
placeholder is a pattern variable.

Loops: see Note [Loops] in "Macrame.Internal.Reader". The clause
readers keep a loop's syntax as Unchecked; the checker turns it into a
Loop; expansion turns a Loop into the list of its copies. In code, an
equation, an alternative or a signature loop is a site of kind
LoopSite, and the writer puts the copies in the placeholder's place.

Not supported: ListTuplePuns turned off. Then [a] and () mean other
things, and the reader doesn't notice.
-}

-- | A piece of syntax. 'at' is where it was written; it plays no part
-- in identity.
data Term = Term {at :: SrcSpan, metadata :: [Piece], node :: Node}

-- | The forms of a term. See Note [Terms].
data Node
  = Ident Identifier
  | Lit Literal
  | -- | A list written out: in brackets, or a @:@ chain ending in one.
    List [Term]
  | -- | Two or more parts, all present, boxed.
    Tuple Term Term [Term]
  | Unit
  | -- | @e :: T@. The right side is read as a type.
    Annotated Term Term
  | -- | The head is never an application without parentheses:
    -- @(C a) b@ is @App (App C [a]) [b]@.
    App Term (NonEmpty Term)
  | -- | @type T@ in an expression; the inner term was read as a type.
    TypeForm Term
  | Use Use
  | -- | A variable bound by the head of a clause, or a placeholder.
    Bound Bound
  | -- | A @:@ chain whose last tail could have a list sort: a 'Bound'
    -- or a 'Use'. With a list as the tail the chain is a 'List'; with
    -- anything else it is opaque.
    ConsChain (NonEmpty Term) Term
  | -- | A node of a shape. Made by the checker, never by the readers.
    Node TagRef [Term]
  | -- | @spread xs@: the elements of the list @xs@, in place. Only an
    -- element of a 'List', a part of a 'Tuple' or an argument of an
    -- 'App', read in a clause. Expansion removes it.
    Spreading Term
  | -- | A loop as written, made by the clause readers. The checker
    -- replaces it with a t'Loop'.
    Unchecked LoopSyntax
  | -- | A checked loop. Expansion replaces it with the list of its
    -- copies.
    Loop Loop
  | -- | Anything else, as GHC parsed it, with holes.
    Code Code

-- | A name.
data Identifier = Identifier
  { -- | As written: qualifier, and the namespace of where it was
    -- written.
    name :: RdrName,
    at :: SrcSpan,
    writtenIn :: Module,
    -- | What it refers to. The readers leave it empty; the checker
    -- fills it for macro names, and for the type named after descOf.
    referent :: Maybe Entity,
    from :: IdentSource,
    meaning :: Meaning
  }

-- | The identifier, at another place and with another meaning. Built
-- in full: @at@ and @meaning@ are fields of other records too, so a
-- record update would be ambiguous.
identifierWith :: SrcSpan -> Meaning -> Identifier -> Identifier
identifierWith at m i =
  Identifier
    { name = i.name,
      at,
      writtenIn = i.writtenIn,
      referent = i.referent,
      from = i.from,
      meaning = m
    }

-- | The identifier, with another meaning.
withMeaning :: Meaning -> Identifier -> Identifier
withMeaning m i = identifierWith i.at m i

-- | Where a name comes from. Set where the identifier is built.
data IdentSource
  = -- | Written in a macro clause, of the module 'writtenIn'.
    FromClause
  | -- | Written in module code: at a use, in an argument.
    FromCode
  | -- | Built by a name binding.
    FromBuilt
  | -- | A name of a description read by descOf.
    FromDescription
  deriving (Eq, Show)

-- | What a name of a loaded clause meant where it was written. The name
-- keeps its spelling: terms compare as written. See
-- Note [Names resolved where they are written] in
-- "Macrame.Internal.References".
data Meaning
  = NotLookedUp
  | LookedUp NameAnswers
  | -- | Written in a clause of this module: GHC resolves it. See
    -- Note [Captured names] in "Macrame.Internal.Capture".
    WrittenHere Written
  | -- | Not a meaning but a result: the name landed, and this is the
    -- name to write.
    Decided RdrName

-- | What a name of a clause was, looked up where it was written, in
-- both name spaces.
data NameAnswers = NameAnswers
  { -- | As a value or a data constructor.
    asValue :: Resolution,
    -- | As a type. Never found for a lowercase name.
    asType :: Resolution,
    -- | Where it was written, and the text of its clause, to quote it.
    writtenAt :: SrcSpan,
    clauseText :: Maybe String
  }

-- | Where a name of this module's clauses was written: the clause, the
-- name's place in it and the clause's text, to quote it.
data Written = Written
  { clause :: ClauseRef,
    at :: SrcSpan,
    clauseText :: Maybe String
  }

-- | A clause of a module's macro table: its macro, and its place from 0.
data ClauseRef = ClauseRef {macroName :: String, index :: Int}
  deriving (Eq, Ord, Show)

-- | Where a name lands in generated code.
data Landing
  = ValueLanding
  | TypeLanding
  | BinderLanding
  | -- | A method binder of an instance: resolved as a value among the
    -- class's members, never a reference.
    MemberLanding
  deriving (Eq, Show)

-- | A literal, kept as written.
data Literal = Literal
  { -- | The source text, never with a leading @-@.
    written :: FastString,
    value :: LiteralValue
  }

-- | What a literal holds. A number's value has no sign: the sign is
-- apart.
data LiteralValue
  = StringLit FastString
  | CharLit Char
  | IntegerLit Sign Integer
  | FractionalLit Sign FractionalLit

-- | The sign of a number.
data Sign = Positive | Negative
  deriving (Eq)

-- | Whether a literal is a negative number.
isNegative :: Literal -> Bool
isNegative l = case l.value of
  IntegerLit Negative _ -> True
  FractionalLit Negative _ -> True
  _ -> False

-- | One piece of metadata, like @Key "age"@.
data Piece = Piece {tag :: TagRef, fields :: [Term]}

-- | A tag, resolved.
data TagRef = TagRef
  { -- | Always in the data namespace, however it was written.
    written :: LocatedN RdrName,
    constructor :: Entity,
    -- | The constructor's type.
    shape :: Entity
  }

-- | @expand m a1 ... an@.
data Use = MkUse
  { -- | The word @expand@.
    expandAt :: SrcSpan,
    macro :: Identifier,
    arguments :: [Term],
    -- | The sort checker needs it: some sorts take a term written one
    -- way and not the other.
    written :: WrittenAs
  }

-- | The use, with another macro name.
useWithMacro :: Identifier -> Use -> Use
useWithMacro i u = u {macro = i}

-- | The use, with other arguments.
useWithArguments :: [Term] -> Use -> Use
useWithArguments as u = u {arguments = as}

-- | How a use was written: in an expression or in a type.
data WrittenAs = AsExpression | AsType

-- | A variable bound by the head, with the sort of its place.
data Bound = MkBound {name :: LocatedN RdrName, sort :: Sort}

-- Patterns

-- | A pattern of a head, read against the sort of its place. 'at' is
-- the span as written, parentheses included.
data Pattern = Pattern {at :: SrcSpan, sort :: Sort, form :: Form}

-- | The forms of a pattern.
data Form
  = -- | @_@.
    Wild
  | -- | @x@, or an uppercase @T@ at @Con@.
    Var Variable
  | -- | @x\@p@.
    As Variable Pattern
  | -- | @p :\@ q1 :\@ ... :\@ qn@, pieces in source order.
    Tagged Pattern (NonEmpty PiecePattern)
  | -- | @[p1, ..., pn]@ or @[]@.
    ListOf [Pattern]
  | -- | @p : ps@; @ps@ has the sort of the list.
    Cons Pattern Pattern
  | -- | @(p1, p2, ...)@, two or more parts.
    TupleOf Pattern Pattern [Pattern]
  | -- | @()@.
    UnitOf
  | -- | @(p :: t)@.
    AnnotatedBy Pattern Annotation
  | -- | At a shape: one of its tags, its fields read against their sorts.
    NodeOf TagRef [Pattern]
  | -- | A test at @Str@, @Expr@ or @Ty@.
    LitOf Literal
  | -- | A test at @Expr@ or @Ty@: @C p1 .. pn@, the name as written.
    ConOf Identifier [Pattern]

-- | The right side of @::@ in a pattern.
data Annotation = TypeVar Variable | TypeWild

-- | A piece of metadata in a pattern: @Key k@.
data PiecePattern = PiecePattern {tag :: TagRef, fields :: [Pattern]}

-- | A variable of a head, with the sort of its place.
data Variable = Variable {name :: LocatedN RdrName, sort :: Sort}

-- | How a variable is written: @T@ and @t@ are two variables.
spelling :: Variable -> LexicalFastString
spelling v = LexicalFastString (occNameFS (rdrNameOcc (unLoc v.name)))

-- | A checked loop: its qualifiers, in order, and the code repeated
-- once per element.
data Loop = MkLoop {at :: SrcSpan, qualifiers :: [Qualifier], repeated :: Term}

-- | A qualifier of a checked loop.
data Qualifier
  = -- | @p <- xs@: the pattern, read against the sort of the elements.
    Generator Pattern Term
  | -- | @let ...@: name bindings, one value per element.
    LetBindings NameBindings

-- | A loop as written: its qualifiers and the code to repeat, with the
-- loop words and the qualifiers taken off.
data LoopSyntax = MkLoopSyntax
  { -- | The word @each@ or @Each@.
    word :: SrcSpan,
    at :: SrcSpan,
    qualifiers :: [ExprLStmt GhcPs],
    repeated :: RepeatedSyntax
  }

-- | The code a loop repeats, by form.
data RepeatedSyntax
  = -- | The element of a comprehension.
    ElementSyntax (LHsExpr GhcPs)
  | -- | One equation, of the function named by the first pattern.
    EquationSyntax (LHsBind GhcPs)
  | -- | A case alternative, without @Each@.
    AlternativeSyntax (LMatch GhcPs (LHsExpr GhcPs))
  | -- | One signature.
    SignatureSyntax (LSig GhcPs)

-- | A term checked against a sort: a body against the result of its
-- macro, or a use. Made by the checker.
data Sorted = Sorted {result :: Result, term :: Term}

-- | Opaque code: GHC's tree, where every site is a placeholder, and the
-- terms read at the sites. Hole n is @holes !! n@. Build it with
-- 'code'. See Note [Terms].
--
-- 'code' also works out two things from the tree, once: the text that
-- 'identical' compares (@c.rendered@) and the node count of the tree,
-- holes left out, for 'size'. They must not go stale, so the
-- constructor is hidden and the parts (module, tree, holes, text,
-- count) can only be read, as @c.writtenIn@, @c.syntax@, @c.holes@ and
-- @c.rendered@. It is positional because a 'HasField' instance can't
-- live next to a field of the same name. To change a 'Code', use
-- 'relocateCode' or 'withHoles', which keep the text and count right,
-- or rebuild it with 'code'.
data Code = MkCode Module Syntax [Hole] String Int

instance HasField "writtenIn" Code Module where
  getField (MkCode m _ _ _ _) = m

instance HasField "syntax" Code Syntax where
  getField (MkCode _ s _ _ _) = s

instance HasField "holes" Code [Hole] where
  getField (MkCode _ _ hs _ _) = hs

instance HasField "rendered" Code String where
  getField (MkCode _ _ _ r _) = r

-- | Expression, type or declaration syntax, or a case alternative.
data Syntax
  = ExprSyntax (LHsExpr GhcPs)
  | TySyntax (LHsType GhcPs)
  | DeclsSyntax [LHsDecl GhcPs]
  | -- | The alternative a loop repeats.
    AltSyntax (LMatch GhcPs (LHsExpr GhcPs))

-- | A term read at a site of opaque code, and the kind of the site.
data Hole = Hole {site :: SiteKind, term :: Term}

-- | Where a site is in opaque code. See Note [Terms].
data SiteKind
  = -- | An expression.
    ExprSite
  | -- | A type.
    TypeSite
  | -- | Any other name: a binder, a signature, a constructor, a field,
    -- a type variable. Lowercase or uppercase as its spelling says.
    NameSite
  | -- | The operator of an application or a section.
    OperatorSite
  | -- | A pattern variable.
    PatternSite
  | -- | A naked line of a declaration quotation.
    LineSite
  | -- | A @spread@ in code: its term is the list, and it stands for
    -- the elements.
    SpreadSite Elements
  | -- | A loop in code that repeats equations, alternatives or
    -- signatures: its term is the loop, and it stands for the copies.
    LoopSite LoopForm
  deriving (Eq, Show)

-- | What a loop site repeats.
data LoopForm = EquationForm | AlternativeForm | SignatureForm
  deriving (Eq, Show)

-- | What the elements of a spread in code are.
data Elements
  = -- | Expressions: arguments, list elements, tuple parts.
    ExprElements
  | -- | Types: arguments, fields, list elements, tuple parts, a
    -- deriving list, a context.
    TypeElements
  | -- | Record fields of a declaration.
    FieldElements
  | -- | Constructors of a data declaration.
    ConstructorElements
  | -- | Fresh names: the arguments of a constructor pattern.
    PatternElements
  deriving (Eq, Show)

-- | Opaque code, with its text and node count worked out once.
code :: Module -> Syntax -> [Hole] -> Code
code m s hs = MkCode m s hs (render s) (syntaxNodes s)
  where
    -- The markers of 'Macrame.Internal.Regroup' are left out.
    render x = showSDocOneLine defaultSDocContext $ case x of
      ExprSyntax e -> ppr (unparen (withoutApart e))
      TySyntax t -> ppr (unparen t)
      DeclsSyntax ds -> hsep (punctuate semi (map (ppr . unparen . withoutApart) ds))
      AltSyntax a -> ppr (unparen (withoutApart a))

-- | Where something is written, with the offsets in the source. Two
-- places of a module can have the same file, line and column: a file
-- included twice, a LINE pragma used twice. The offsets tell them apart.
-- In clauses loaded from another module each clause's offsets start at
-- 0, so there they only tell apart places of one clause.
data SourcePlace = SourcePlace {at :: RealSrcSpan, offsets :: Strict.Maybe BufSpan}
  deriving (Eq, Ord)

-- | The place of a location, if it is in a file.
sourcePlace :: SrcSpan -> Maybe SourcePlace
sourcePlace s = case s of
  RealSrcSpan r b -> Just SourcePlace {at = r, offsets = b}
  UnhelpfulSpan _ -> Nothing

-- | The code with every location of its tree changed: a name's by the
-- function, any other to the one given. A placeholder is no name.
-- What is around a name and has its location, like the label of a pun,
-- changes with it. The text and the count stay: they don't depend on
-- locations.
relocateCode :: (SrcSpan -> SrcSpan) -> SrcSpan -> Code -> Code
relocateCode ofName at (MkCode m s hs r n) = MkCode m relocated hs r n
  where
    relocated = case s of
      ExprSyntax e -> ExprSyntax (relocate to e)
      TySyntax t -> TySyntax (relocate to t)
      DeclsSyntax ds -> DeclsSyntax (relocate to ds)
      AltSyntax a -> AltSyntax (relocate to a)
    to l
      | Strict.Just b <- getBufSpan l, Set.member b names = ofName l
      | otherwise = at
    names = Set.fromList (withSyntax nameOffsets s)

-- | The offsets of the names inside, placeholders left out.
nameOffsets :: (Data a) => a -> [BufSpan]
nameOffsets x = case cast x of
  Just (n :: LocatedN RdrName)
    | Nothing <- placeholderIndex (unLoc n),
      Strict.Just b <- getBufSpan (getLocA n) ->
        [b]
    | otherwise -> []
  Nothing
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ nameOffsets x)

-- | Every location inside, changed.
relocate :: forall a. (Data a) => (SrcSpan -> SrcSpan) -> a -> a
relocate to x
  | Just Refl <- eqT @a @SrcSpan = to x
  | noSyntaxInside x = x
  | otherwise = gmapT (relocate to) x

-- | The code with its tree changed by a function on its parts, like a
-- name resolved. The text and the count stay as written: terms
-- compare as written, and the size limits don't change with names.
resolveCode :: (Monad m) => (forall a. (Data a) => a -> m a) -> Code -> m Code
resolveCode f (MkCode m s hs r n) = (\s' -> MkCode m s' hs r n) <$> onSyntax s
  where
    onSyntax x = case x of
      ExprSyntax e -> ExprSyntax <$> f e
      TySyntax t -> TySyntax <$> f t
      DeclsSyntax ds -> DeclsSyntax <$> f ds
      AltSyntax a -> AltSyntax <$> f a

-- | A query on the tree of some syntax, whatever its kind.
withSyntax :: (forall a. (Data a) => a -> r) -> Syntax -> r
withSyntax f s = case s of
  ExprSyntax e -> f e
  TySyntax t -> f t
  DeclsSyntax ds -> f ds
  AltSyntax a -> f a

-- | The code with other holes. The count leaves holes out.
withHoles :: [Hole] -> Code -> Code
withHoles hs (MkCode m s _ r n) = MkCode m s hs r n

-- | The placeholder for hole n, in a namespace. See Note [Terms].
placeholder :: Int -> NameSpace -> RdrName
placeholder n ns = Unqual (mkOccNameFS ns (fsLit (placeholderPrefix ++ show n)))

-- | The number of a placeholder. Nothing for any other name.
placeholderIndex :: RdrName -> Maybe Int
placeholderIndex r = case r of
  Unqual o -> case splitAt (length placeholderPrefix) (occNameString o) of
    (p, ds@(_ : _)) | p == placeholderPrefix, all isDigit ds -> Just (read ds)
    _ -> Nothing
  _ -> Nothing

placeholderPrefix :: String
placeholderPrefix = "Hole%"

-- Parentheses around atoms

-- | Drop parentheses around atoms (a name, a literal, a list, a tuple,
-- other parentheses), everywhere. Other parentheses change the meaning
-- and stay.
unparen :: forall a. (Data a) => a -> a
unparen x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = case gmapT unparen x of
      L _ (HsPar _ inner) | atomicExpr (unLoc inner) -> inner
      e -> e
  | Just Refl <- eqT @a @(LHsType GhcPs) = case gmapT unparen x of
      L _ (HsParTy _ inner) | atomicType (unLoc inner) -> inner
      t -> t
  | noSyntaxInside x = x
  | otherwise = gmapT unparen x

-- | Whether an expression needs no parentheses to stand as one.
atomicExpr :: HsExpr GhcPs -> Bool
atomicExpr e = case e of
  HsVar {} -> True
  HsOverLit _ ol -> case ol.ol_val of
    HsIntegral il -> not il.il_neg
    HsFractional fl -> not fl.fl_neg
    HsIsString {} -> True
  HsLit {} -> True
  ExplicitList {} -> True
  ExplicitTuple {} -> True
  HsPar {} -> True
  _ -> False

-- | Whether a type needs no parentheses to stand as one.
atomicType :: HsType GhcPs -> Bool
atomicType t = case t of
  HsTyVar {} -> True
  HsTyLit {} -> True
  HsListTy {} -> True
  HsExplicitListTy {} -> True
  HsTupleTy {} -> True
  HsExplicitTupleTy {} -> True
  HsParTy {} -> True
  _ -> False

-- | Types with no syntax inside, not worth walking into. A name has
-- none either: a pass that looks at names checks them first.
noSyntaxInside :: (Data a) => a -> Bool
noSyntaxInside x
  | Just (_ :: SrcSpan) <- cast x = True
  | Just (_ :: FastString) <- cast x = True
  | Just (_ :: String) <- cast x = True
  | Just (_ :: RdrName) <- cast x = True
  | otherwise = False

-- Identity

-- | Whether two terms are the same: the same forms, names as written
-- and from the same module, literals as written, metadata in the same
-- order. Positions don't count. Opaque code is the same when its text,
-- with parentheses around atoms dropped, is the same, and so are its
-- holes and its module. Head variables are the same by spelling: they
-- come from one clause. How a use was written doesn't count.
identical :: Term -> Term -> Bool
identical a b = all2 samePiece a.metadata b.metadata && sameNode a.node b.node

sameNode :: Node -> Node -> Bool
sameNode a b = case (a, b) of
  (Ident x, Ident y) -> sameIdentifier x y
  (Lit x, Lit y) -> sameLiteral x y
  (List xs, List ys) -> all2 identical xs ys
  (Tuple x1 x2 xs, Tuple y1 y2 ys) -> all2 identical (x1 : x2 : xs) (y1 : y2 : ys)
  (Unit, Unit) -> True
  (Annotated x t, Annotated y u) -> identical x y && identical t u
  (App f xs, App g ys) ->
    identical f g && all2 identical (NonEmpty.toList xs) (NonEmpty.toList ys)
  (TypeForm x, TypeForm y) -> identical x y
  (Use x, Use y) ->
    sameIdentifier x.macro y.macro && all2 identical x.arguments y.arguments
  (Bound x, Bound y) -> boundSpelling x == boundSpelling y
  (ConsChain xs s, ConsChain ys t) ->
    all2 identical (NonEmpty.toList xs) (NonEmpty.toList ys) && identical s t
  (Node t xs, Node u ys) -> t.constructor == u.constructor && all2 identical xs ys
  (Spreading x, Spreading y) -> identical x y
  -- Loops are gone before terms are compared.
  (Unchecked _, _) -> loopPanic "identical"
  (Loop _, _) -> loopPanic "identical"
  (_, Unchecked _) -> loopPanic "identical"
  (_, Loop _) -> loopPanic "identical"
  (Code x, Code y) ->
    x.writtenIn == y.writtenIn
      && sameSyntax x.syntax y.syntax
      && x.rendered == y.rendered
      && all2 identical (map (.term) x.holes) (map (.term) y.holes)
  _ -> False
  where
    sameSyntax x y = case (x, y) of
      (ExprSyntax _, ExprSyntax _) -> True
      (TySyntax _, TySyntax _) -> True
      (DeclsSyntax _, DeclsSyntax _) -> True
      (AltSyntax _, AltSyntax _) -> True
      _ -> False
    boundSpelling v = occNameFS (rdrNameOcc (unLoc v.name))

-- | The same literal: the same text as written, the same kind and
-- sign. So @0x10@ is not @16@.
sameLiteral :: Literal -> Literal -> Bool
sameLiteral x y = x.written == y.written && sameKind x.value y.value
  where
    sameKind a b = case (a, b) of
      (StringLit _, StringLit _) -> True
      (CharLit _, CharLit _) -> True
      (IntegerLit s _, IntegerLit t _) -> s == t
      (FractionalLit s _, FractionalLit t _) -> s == t
      _ -> False

samePiece :: Piece -> Piece -> Bool
samePiece p q = p.tag.constructor == q.tag.constructor && all2 identical p.fields q.fields

sameIdentifier :: Identifier -> Identifier -> Bool
sameIdentifier x y = x.writtenIn == y.writtenIn && sameName x.name y.name

-- | The same name as written, whatever its namespace.
sameName :: RdrName -> RdrName -> Bool
sameName a b = case (a, b) of
  (Unqual x, Unqual y) -> occNameFS x == occNameFS y
  (Qual m x, Qual n y) -> m == n && occNameFS x == occNameFS y
  (Orig m x, Orig n y) -> m == n && occNameFS x == occNameFS y
  (Exact x, Exact y) -> x == y
  _ -> False

all2 :: (a -> b -> Bool) -> [a] -> [b] -> Bool
all2 f xs ys = length xs == length ys && and (zipWith f xs ys)

-- Size

-- | How big a term is: one per term, piece and identifier, and for
-- opaque code one per expression, type and pattern node of its tree.
size :: Term -> Int
size t = 1 + sum (map piece t.metadata) + nodeSize t.node
  where
    piece p = 1 + sum (map size p.fields)

nodeSize :: Node -> Int
nodeSize n = case n of
  Ident _ -> 1
  Lit _ -> 0
  List xs -> sum (map size xs)
  Tuple a b cs -> sum (map size (a : b : cs))
  Unit -> 0
  Annotated e t -> size e + size t
  App f xs -> size f + sum (fmap size xs)
  TypeForm x -> size x
  Use u -> 1 + sum (map size u.arguments)
  Bound _ -> 1
  ConsChain xs t -> sum (fmap size xs) + size t
  Node _ xs -> sum (map size xs)
  Spreading x -> size x
  -- Loops are gone before terms are measured.
  Unchecked _ -> loopPanic "size"
  Loop _ -> loopPanic "size"
  Code (MkCode _ _ hs _ k) -> k + sum (map (size . (.term)) hs)

loopPanic :: String -> a
loopPanic f = pprPanic ("Macrame.Internal.Term." ++ f) (text "a loop")

-- | The expression, type and pattern nodes of some syntax.
syntaxNodes :: Syntax -> Int
syntaxNodes s = case s of
  ExprSyntax e -> nodes e
  TySyntax ty -> nodes ty
  DeclsSyntax ds -> nodes ds
  AltSyntax m -> nodes m

-- | The expression, type and pattern nodes inside. A marker of
-- 'Macrame.Internal.Regroup' counts none.
nodes :: (Data a) => a -> Int
nodes x
  | noSyntaxInside x = 0
  | Just (b :: LHsBind GhcPs) <- cast x, isApart b = 0
  | otherwise = here + sum (gmapQ nodes x)
  where
    here
      | Just (_ :: HsExpr GhcPs) <- cast x = 1
      | Just (_ :: HsType GhcPs) <- cast x = 1
      | Just (_ :: Pat GhcPs) <- cast x = 1
      | otherwise = 0

-- Erasure

-- | Drop the metadata, everywhere, holes included.
erase :: Term -> Term
erase t = t {metadata = [], node = eraseNode t.node}

eraseNode :: Node -> Node
eraseNode n = case n of
  Ident _ -> n
  Lit _ -> n
  List xs -> List (map erase xs)
  Tuple a b cs -> Tuple (erase a) (erase b) (map erase cs)
  Unit -> n
  Annotated e t -> Annotated (erase e) (erase t)
  App f xs -> App (erase f) (fmap erase xs)
  TypeForm x -> TypeForm (erase x)
  Use u -> Use u {arguments = map erase u.arguments}
  Bound _ -> n
  ConsChain xs t -> ConsChain (fmap erase xs) (erase t)
  Node t xs -> Node t (map erase xs)
  Spreading x -> Spreading (erase x)
  Unchecked _ -> n
  Loop l -> Loop (onLoop erase l)
  Code c -> Code (withHoles (map eraseHole c.holes) c)
  where
    eraseHole h = Hole {site = h.site, term = erase h.term}

-- | Each part of a node that is a term, changed: list elements, tuple
-- parts, both sides of an annotation, an application, a @type@ form, a
-- @:@ chain, the fields of a shape node, a spread operand. Other nodes
-- (names, literals, uses, loops, code) stay as they are.
traverseParts :: (Applicative f) => (Term -> f Term) -> Node -> f Node
traverseParts f n = case n of
  List xs -> List <$> traverse f xs
  Tuple a b cs -> Tuple <$> f a <*> f b <*> traverse f cs
  Annotated e ty -> Annotated <$> f e <*> f ty
  App g xs -> App <$> f g <*> traverse f xs
  TypeForm x -> TypeForm <$> f x
  ConsChain xs tl -> ConsChain <$> traverse f xs <*> f tl
  Node tg xs -> Node tg <$> traverse f xs
  Spreading x -> Spreading <$> f x
  _ -> pure n

-- | The parts of a node that are terms, as 'traverseParts' visits them.
subterms :: Node -> [Term]
subterms = getConst . traverseParts (\t -> Const [t])

-- | Every tag in a term, in its metadata, parts and holes.
tagsIn :: Term -> [TagRef]
tagsIn t = concatMap piece t.metadata ++ inNode t.node
  where
    piece p = p.tag : concatMap tagsIn p.fields
    inNode n = case n of
      Ident _ -> []
      Lit _ -> []
      List xs -> concatMap tagsIn xs
      Tuple a b cs -> concatMap tagsIn (a : b : cs)
      Unit -> []
      Annotated e ty -> tagsIn e ++ tagsIn ty
      App f xs -> tagsIn f ++ concatMap tagsIn xs
      TypeForm x -> tagsIn x
      Use u -> concatMap tagsIn u.arguments
      Bound _ -> []
      ConsChain xs tl -> concatMap tagsIn xs ++ tagsIn tl
      Node tg xs -> tg : concatMap tagsIn xs
      Spreading x -> tagsIn x
      Unchecked _ -> []
      Loop l -> concatMap tagsIn (loopTerms l)
      Code c -> concatMap (tagsIn . (.term)) c.holes

-- | Every macro a term names: the macro of each use and each macro
-- name passed, in its parts, arguments, metadata and holes. Only
-- names the checker resolved. The type named after descOf comes too:
-- it is local, and never a macro.
referents :: Term -> [Entity]
referents t = concatMap piece t.metadata ++ inNode t.node
  where
    piece p = concatMap referents p.fields
    inNode n = case n of
      Ident i -> maybe [] pure i.referent
      Lit _ -> []
      List xs -> concatMap referents xs
      Tuple a b cs -> concatMap referents (a : b : cs)
      Unit -> []
      Annotated e ty -> referents e ++ referents ty
      App f xs -> referents f ++ concatMap referents xs
      TypeForm x -> referents x
      Use u -> maybe [] pure u.macro.referent ++ concatMap referents u.arguments
      Bound _ -> []
      ConsChain xs tl -> concatMap referents xs ++ referents tl
      Node _ xs -> concatMap referents xs
      Spreading x -> referents x
      Unchecked _ -> []
      Loop l -> concatMap referents (loopTerms l)
      Code c -> concatMap (referents . (.term)) c.holes

-- | A loop with each of its terms changed: generator lists and the
-- repeated term.
onLoop :: (Term -> Term) -> Loop -> Loop
onLoop f l = MkLoop {at = l.at, qualifiers = map q l.qualifiers, repeated = f l.repeated}
  where
    q x = case x of
      Generator p xs -> Generator p (f xs)
      LetBindings _ -> x

-- | The terms of a loop: generator lists and the repeated term.
loopTerms :: Loop -> [Term]
loopTerms l = [xs | Generator _ xs <- l.qualifiers] ++ [l.repeated]

-- Printing

-- | A term, for tests and debugging. Not for users: opaque code shows
-- its placeholders.
pprTerm :: Term -> SDoc
pprTerm t = case t.metadata of
  [] -> pprNode t.node
  ps -> hsep (base : concatMap (\p -> [text ":@", pprPiece p]) ps)
  where
    base
      | atomicNode t.node = pprNode t.node
      | otherwise = parens (pprNode t.node)

-- | A term where a part goes: in parentheses unless atomic.
operand :: Term -> SDoc
operand t
  | null t.metadata && atomicNode t.node = pprTerm t
  | otherwise = parens (pprTerm t)

atomicNode :: Node -> Bool
atomicNode n = case n of
  Ident _ -> True
  Lit l -> not (isNegative l)
  List _ -> True
  Tuple {} -> True
  Unit -> True
  Annotated _ _ -> True
  Bound _ -> True
  Unchecked _ -> True
  Loop _ -> True
  Code _ -> True
  _ -> False

pprNode :: Node -> SDoc
pprNode n = case n of
  Ident i -> pprPrefixOcc i.name
  Lit l -> (if isNegative l then char '-' else empty) <> ftext l.written
  List xs -> brackets (commas xs)
  Tuple a b cs -> parens (commas (a : b : cs))
  Unit -> text "()"
  Annotated e ty -> parens (pprTerm e <+> text "::" <+> pprTerm ty)
  App f xs -> hsep (operand f : map operand (NonEmpty.toList xs))
  TypeForm x -> text "type" <+> operand x
  Use u -> hsep (text "expand" : pprPrefixOcc u.macro.name : map operand u.arguments)
  Bound b -> char '<' <> pprPrefixOcc (unLoc b.name) <> char '>'
  ConsChain xs tl ->
    hsep (intersperse (char ':') (map operand (NonEmpty.toList xs ++ [tl])))
  Node tg xs -> hsep (pprPrefixOcc (unLoc tg.written) : map operand xs)
  Spreading x -> text "spread" <+> operand x
  Unchecked l -> case l.repeated of
    ElementSyntax e -> loopBrackets (ppr e) (map ppr l.qualifiers)
    EquationSyntax b -> loopBraces (ppr b) (map ppr l.qualifiers)
    AlternativeSyntax m -> loopBraces (ppr m) (map ppr l.qualifiers)
    SignatureSyntax s -> loopBraces (ppr s) (map ppr l.qualifiers)
  Loop l -> case l.repeated.node of
    Code c | not (isExpr c.syntax) -> loopBraces (pprTerm l.repeated) qualifiers
    _ -> loopBrackets (pprTerm l.repeated) qualifiers
    where
      qualifiers = map qualifier l.qualifiers
  Code c ->
    char '{'
      <> text (kind c.syntax)
      <+> text c.rendered
      <> holeList c.holes
      <> char '}'
  where
    commas xs = hsep (punctuate comma (map pprTerm xs))
    kind s = case s of
      ExprSyntax _ -> "e:"
      TySyntax _ -> "t:"
      DeclsSyntax _ -> "d:"
      AltSyntax _ -> "a:"
    isExpr s = case s of
      ExprSyntax _ -> True
      _ -> False
    -- each [ e | q1, q2 ], or each { code | q1, q2 } for the code forms.
    loopBrackets x qs = text "each" <+> brackets (loopInside x qs)
    loopBraces x qs = text "each" <+> char '{' <> loopInside x qs <> char '}'
    loopInside x qs = x <+> char '|' <+> hsep (punctuate comma qs)
    qualifier q = case q of
      Generator p xs -> pprPattern p <+> text "<-" <+> pprTerm xs
      LetBindings _ -> text "let .."
    holeList hs = case hs of
      [] -> empty
      _ ->
        text " |"
          <+> hsep
            ( punctuate
                comma
                [ text (placeholderPrefix ++ show i) <+> equals <+> pprTerm h.term
                | (i, h) <- zip [0 :: Int ..] hs
                ]
            )

-- | A pattern, for tests and debugging.
pprPattern :: Pattern -> SDoc
pprPattern p = case p.form of
  Wild -> char '_'
  Var v -> pprPrefixOcc (unLoc v.name)
  As v x -> pprPrefixOcc (unLoc v.name) <> char '@' <> patternOperand x
  Tagged x qs ->
    hsep (patternOperand x : concatMap (\q -> [text ":@", piece q]) (toList qs))
  ListOf xs -> brackets (commas xs)
  Cons x xs -> patternOperand x <+> char ':' <+> pprPattern xs
  TupleOf a b cs -> parens (commas (a : b : cs))
  UnitOf -> text "()"
  AnnotatedBy x a -> parens (pprPattern x <+> text "::" <+> annotation' a)
  NodeOf tg xs -> hsep (pprPrefixOcc (unLoc tg.written) : map patternOperand xs)
  LitOf l -> (if isNegative l then char '-' else empty) <> ftext l.written
  ConOf c xs -> hsep (pprPrefixOcc c.name : map patternOperand xs)
  where
    commas xs = hsep (punctuate comma (map pprPattern xs))
    piece q = hsep (pprPrefixOcc (unLoc q.tag.written) : map patternOperand q.fields)
    annotation' a = case a of
      TypeVar v -> pprPrefixOcc (unLoc v.name)
      TypeWild -> char '_'

-- | A pattern where a part goes: in parentheses unless atomic.
patternOperand :: Pattern -> SDoc
patternOperand p
  | atomic = pprPattern p
  | otherwise = parens (pprPattern p)
  where
    atomic = case p.form of
      Wild -> True
      Var _ -> True
      As _ _ -> True
      ListOf _ -> True
      TupleOf {} -> True
      UnitOf -> True
      AnnotatedBy _ _ -> True
      LitOf l -> not (isNegative l)
      NodeOf _ [] -> True
      ConOf _ [] -> True
      _ -> False

pprPiece :: Piece -> SDoc
pprPiece p = hsep (pprPrefixOcc (unLoc p.tag.written) : map operand p.fields)
