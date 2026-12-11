{-# LANGUAGE MonoLocalBinds #-}

-- | Terms: the syntax a macro handles, as values. Pure.
--
-- See Note [Terms].
module Macrame.Internal.Term
  ( -- * Terms
    Term (..),
    Node (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Sign (..),
    isNegative,
    Piece (..),
    TagRef (..),
    Use (..),
    Sorted (..),

    -- * Opaque code
    Code (writtenIn, syntax, holes, rendered),
    Syntax (..),
    code,
    placeholder,
    placeholderIndex,

    -- * Operations
    identical,
    sameName,
    sameLiteral,
    size,
    erase,
    tagsIn,
    pprTerm,

    -- * Internal
    noSyntaxInside,
    atomicExpr,
    atomicType,
  )
where

import Data.Char (isDigit)
import Data.Data (Data, gmapQ, gmapT)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Data.FastString (FastString, fsLit)
import GHC.Hs
  ( GhcPs,
    HsExpr (..),
    HsOverLit (..),
    HsType (..),
    LHsExpr,
    LHsType,
    OverLitVal (..),
    Pat,
  )
import GHC.Parser.Annotation (LocatedN)
import GHC.Types.Name.Occurrence (NameSpace, mkOccNameFS, occNameFS, occNameString)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SourceText (FractionalLit (..), IntegralLit (..))
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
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
    showSDocOneLine,
    text,
    (<+>),
    (<>),
  )
import Macrame.Internal.Scope (Entity)
import Macrame.Internal.Sort (Sort)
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
operators. Inside it, each use of expand and each :@ chain (a site) is
read as a term and kept in a list of holes. In the tree, the site
becomes a placeholder: a name spelled Hole%<n>, n its place in the
list. The writer fills each placeholder by where it stands: an
expression, a type or a name.

Hole%<n> can't be written in source (% is not an identifier
character) and isn't a fresh name (those start with _). If one leaked,
GHC would reject it as an unbound constructor.

Identifiers keep the name as written. The writers remake its namespace
from its spelling and where it goes.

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
  | -- | A node of a shape. The readers never make it.
    Node TagRef [Term]
  | -- | Anything else, as GHC parsed it, with holes.
    Code Code

-- | A name.
data Identifier = Identifier
  { -- | As written: qualifier, and the namespace of where it was
    -- written.
    name :: RdrName,
    at :: SrcSpan,
    writtenIn :: Module,
    -- | What it refers to. The readers leave it empty.
    referent :: Maybe Entity
  }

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
    arguments :: [Term]
  }

-- | A term read against a sort. Nothing makes it yet.
data Sorted = Sorted {sort :: Sort, term :: Term}

-- | Opaque code: GHC's tree, where every site is a placeholder, and the
-- terms read at the sites. Hole n is @holes !! n@. Build it with
-- 'code'. See Note [Terms].
data Code = MkCode
  { writtenIn :: Module,
    syntax :: Syntax,
    holes :: [Term],
    -- | The text identity compares. See 'identical'.
    rendered :: String
  }

-- | Expression or type syntax.
data Syntax = ExprSyntax (LHsExpr GhcPs) | TySyntax (LHsType GhcPs)

-- | Opaque code, with its text for 'identical' worked out once.
code :: Module -> Syntax -> [Term] -> Code
code m s hs = MkCode {writtenIn = m, syntax = s, holes = hs, rendered = render s}
  where
    render x = showSDocOneLine defaultSDocContext $ case x of
      ExprSyntax e -> ppr (unparen e)
      TySyntax t -> ppr (unparen t)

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
-- holes and its module.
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
  (Node t xs, Node u ys) -> t.constructor == u.constructor && all2 identical xs ys
  (Code x, Code y) ->
    x.writtenIn == y.writtenIn
      && sameSyntax x.syntax y.syntax
      && x.rendered == y.rendered
      && all2 identical x.holes y.holes
  _ -> False
  where
    sameSyntax x y = case (x, y) of
      (ExprSyntax _, ExprSyntax _) -> True
      (TySyntax _, TySyntax _) -> True
      _ -> False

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
  Node _ xs -> sum (map size xs)
  Code c -> syntaxNodes c.syntax + sum (map size c.holes)
  where
    syntaxNodes s = case s of
      ExprSyntax e -> nodes e
      TySyntax ty -> nodes ty

-- | The expression, type and pattern nodes inside.
nodes :: (Data a) => a -> Int
nodes x
  | noSyntaxInside x = 0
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
  Node t xs -> Node t (map erase xs)
  Code c -> Code c {holes = map erase c.holes}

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
      Node tg xs -> tg : concatMap tagsIn xs
      Code c -> concatMap tagsIn c.holes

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
  Node tg xs -> hsep (pprPrefixOcc (unLoc tg.written) : map operand xs)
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
    holeList hs = case hs of
      [] -> empty
      _ ->
        text " |"
          <+> hsep
            ( punctuate
                comma
                [ text (placeholderPrefix ++ show i) <+> equals <+> pprTerm h
                | (i, h) <- zip [0 :: Int ..] hs
                ]
            )

pprPiece :: Piece -> SDoc
pprPiece p = hsep (pprPrefixOcc (unLoc p.tag.written) : map operand p.fields)
