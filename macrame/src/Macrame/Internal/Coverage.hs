-- | Whether the clauses of a macro cover every argument its signature
-- allows. Pure.
--
-- See Note [Coverage].
module Macrame.Internal.Coverage
  ( -- * Coverage
    Coverage (..),
    Missing (..),
    Witness (..),
    Constructor,
    uncovered,
    coverage,
    canFail,

    -- * Printing
    MissingLines (..),
    missingLines,
    pprMissing,
  )
where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import GHC.Utils.Outputable
  ( SDoc,
    brackets,
    char,
    comma,
    hsep,
    parens,
    ppr,
    punctuate,
    text,
    (<+>),
  )
import Macrame.Internal.Diagnostic (Rest (..), Shown (..))
import Macrame.Internal.Pattern
  ( Form (..),
    Head (..),
    Pattern (..),
    isTestSort,
    spelling,
    variablesOf,
  )
import Macrame.Internal.Scope (Entity (..))
import Macrame.Internal.Sort (ShapeDecl (..), Sort, Tag (..))
import Macrame.Internal.Sort qualified as Sort
import Macrame.Internal.Term (TagRef (..))

{- Note [Coverage]

A macro is complete when every argument list its signature allows
matches some clause. The check works on rows: a row is the patterns of
one clause.

Some rows are dropped first, because they cover nothing for sure:
- a row with ':@' anywhere: a piece of metadata may be missing;
- a row with a repeated variable: the two terms may differ;
- a row with a test anywhere: a literal, a constructor as written, or a
  list, tuple, unit or '::' pattern at Expr or Ty.
Dropping a test is exact: Expr, Ty and Str have infinitely many terms
that no test matches, so a test never covers its place.

What is left is wildcards and splits. Lists are Nil and Cons, so [a, b]
is a : b : []. The sorts fall in three classes:
- structured: lists, tuples, unit, 'a ::: b' and shapes. A shape has
  its tags, in order. A shape with no tags has no values, so a place of
  that sort is covered.
- opaque: Expr, Ty, Var, Con, Str, macros and sort variables. Only a
  wildcard is left there.
- unknown: a shape missing from the map. It can't happen, but if it
  does, the rows that split there are dropped, so it never gives a
  wrong Complete.

The search looks at the first column. At a structured sort where some
row splits, it tries each constructor: it keeps the rows with that
constructor (fields first) and the wildcard rows (one wildcard per
field). Otherwise it drops the column. A split happens only where some
row has a Split, and that row then loses it or is dropped, so the
total size of the splits goes down. The other branches remove a
column. So it ends.

canFail is the same search on a single row.

The missing lists come out lazily. Forcing all of them can take
exponential time, so callers take a prefix (missingLines), and only
Complete or Incomplete is ever kept.

The lines print patterns like GHC, with parentheses only where Haskell
needs them: Node _ : _. Macrame.Internal.Pattern.pprPattern (debug)
puts chain elements in parentheses: (Node _) : _. This differs on
purpose.
-}

-- * Coverage

-- | Whether the clauses of a macro cover every argument its signature
-- allows.
data Coverage = Complete | Incomplete (NonEmpty Missing)

-- | Arguments that no clause matches: one pattern per parameter.
newtype Missing = Missing [Witness]

-- | A pattern of what is not matched.
data Witness = Any | Built Constructor [Witness]

-- | A constructor of a structured sort.
data Constructor
  = NilC
  | ConsC
  | TupleC
  | UnitC
  | AnnotatedC
  | -- | A tag of a shape.
    TagC Entity
  deriving (Eq)

-- | The argument lists no row covers, lazily. Rows with metadata, a
-- repeated variable or a test are dropped first.
uncovered :: Map Entity ShapeDecl -> [Sort] -> [[Pattern]] -> [Missing]
uncovered shapes sorts rows = map Missing (missing shapes sorts (mapMaybe row rows))

-- | A whole macro.
coverage :: Map Entity ShapeDecl -> [Sort] -> NonEmpty Head -> Coverage
coverage shapes sorts hs = case uncovered shapes sorts (map (.patterns) (toList hs)) of
  [] -> Complete
  m : ms -> Incomplete (m :| ms)

-- | Whether one pattern can fail on a term of its sort.
canFail :: Map Entity ShapeDecl -> Pattern -> Bool
canFail shapes p = not (null (uncovered shapes [p.sort] [[p]]))

-- * Printing

-- | The missing lists a warning shows: at most 4, and whether there are
-- more.
data MissingLines = MissingLines {shown :: NonEmpty Shown, rest :: Rest}

-- | The first 4 missing lists. Forces at most 5.
missingLines :: NonEmpty Missing -> MissingLines
missingLines (m :| ms) =
  MissingLines
    { shown = fmap (Shown . pprMissing) (m :| take 3 ms),
      rest = if null (drop 3 ms) then AllShown else MoreNotShown
    }

-- | A missing list, one pattern per argument.
pprMissing :: Missing -> SDoc
pprMissing (Missing ws) = hsep (map argument ws)

-- * Internal

-- | A pattern with only what matters for coverage.
data Pat = Anything | Split Constructor [Pat]

-- | A row, or 'Nothing' if it covers nothing for sure.
row :: [Pattern] -> Maybe [Pat]
row ps
  | repeated = Nothing
  | otherwise = traverse simplify ps
  where
    names = map spelling (concatMap variablesOf ps)
    repeated = Set.size (Set.fromList names) /= length names

-- | A pattern as a 'Pat', or 'Nothing' if it has a test or metadata.
simplify :: Pattern -> Maybe Pat
simplify p = case p.form of
  Wild -> Just Anything
  Var _ -> Just Anything
  As _ x -> simplify x
  Tagged _ _ -> Nothing
  LitOf _ -> Nothing
  ConOf _ _ -> Nothing
  _ | isTestSort p.sort -> Nothing
  ListOf xs -> foldr (\x t -> cons <$> simplify x <*> t) (Just (Split NilC [])) xs
  Cons x xs -> cons <$> simplify x <*> simplify xs
  TupleOf a b cs -> Split TupleC <$> traverse simplify (a : b : cs)
  UnitOf -> Just (Split UnitC [])
  AnnotatedBy x _ -> Split AnnotatedC . (: []) <$> simplify x
  NodeOf tg xs -> Split (TagC tg.constructor) <$> traverse simplify xs
  where
    cons x t = Split ConsC [x, t]

-- | What the values of a sort are made of.
data Makeup
  = -- | Nothing to split on.
    Opaque
  | -- | A shape missing from the map.
    Unknown
  | -- | The constructors, in order.
    Structured [Alternative]

-- | A constructor of a sort and the sorts of its fields.
data Alternative = Alternative {constructor :: Constructor, fields :: [Sort]}

-- | The constructors of a sort, with the sorts of their fields.
makeup :: Map Entity ShapeDecl -> Sort -> Makeup
makeup shapes s = case s of
  Sort.List e -> Structured [alt NilC [], alt ConsC [e, s]]
  Sort.Tuple a b cs -> Structured [alt TupleC (a : b : cs)]
  Sort.Unit -> Structured [alt UnitC []]
  Sort.Annotated a _ -> Structured [alt AnnotatedC [a]]
  Sort.Shape e -> case Map.lookup e shapes of
    Just d -> Structured [alt (TagC t.name) t.fields | t <- d.tags]
    Nothing -> Unknown
  Sort.Leaf _ -> Opaque
  Sort.Macro _ -> Opaque
  Sort.Variable _ -> Opaque
  where
    alt c fs = Alternative {constructor = c, fields = fs}

-- | The argument lists the rows don't cover. See Note [Coverage].
missing :: Map Entity ShapeDecl -> [Sort] -> [[Pat]] -> [[Witness]]
missing shapes sorts rows = case sorts of
  [] -> if null rows then [[]] else []
  s : ss -> case makeup shapes s of
    Opaque -> (Any :) <$> missing shapes ss [ps | _ : ps <- rows]
    Unknown -> (Any :) <$> missing shapes ss [ps | Anything : ps <- rows]
    Structured [] -> []
    Structured as
      | not (any splits rows) -> (Any :) <$> missing shapes ss [ps | _ : ps <- rows]
      | otherwise ->
          concatMap
            (\a -> rebuild a <$> missing shapes (a.fields ++ ss) (specialise a rows))
            as
  where
    splits r = case r of
      Split _ _ : _ -> True
      _ -> False

-- | The rows that can match a constructor here, its fields first.
specialise :: Alternative -> [[Pat]] -> [[Pat]]
specialise a rows =
  [ case p of
      Anything -> map (const Anything) a.fields ++ ps
      Split _ xs -> xs ++ ps
  | p : ps <- rows,
    matches p
  ]
  where
    matches p = case p of
      Anything -> True
      Split c _ -> c == a.constructor

-- | Put the witnesses of the fields back under the constructor.
rebuild :: Alternative -> [Witness] -> [Witness]
rebuild a ws = Built a.constructor (take n ws) : drop n ws
  where
    n = length a.fields

-- ** Printing

-- | A witness as written, with no parentheses around it.
top :: Witness -> SDoc
top w = case w of
  Any -> char '_'
  Built NilC _ -> text "[]"
  Built ConsC _ -> case chain w of
    (xs, Nothing) -> brackets (hsep (punctuate comma (map top xs)))
    (xs, Just t) -> hsep (punctuate (text " :") (map element xs ++ [top t]))
  Built TupleC xs -> parens (hsep (punctuate comma (map top xs)))
  Built UnitC _ -> text "()"
  Built AnnotatedC xs -> parens (hsep (map top xs) <+> text "::" <+> char '_')
  Built (TagC e) xs -> hsep (ppr e.occ : map argument xs)

-- | The elements of a @:@ chain, and its tail if it doesn't end in @[]@.
chain :: Witness -> ([Witness], Maybe Witness)
chain w = case w of
  Built ConsC [x, t] -> let (xs, end) = chain t in (x : xs, end)
  Built NilC _ -> ([], Nothing)
  _ -> ([], Just w)

-- | A @:@ chain that is not written as a list.
isChain :: Witness -> Bool
isChain w = case w of
  Built ConsC _ -> case chain w of
    (_, Just _) -> True
    (_, Nothing) -> False
  _ -> False

-- | An argument of the line, or a field of a tag.
argument :: Witness -> SDoc
argument w = case w of
  Built (TagC _) (_ : _) -> parens (top w)
  _ | isChain w -> parens (top w)
  _ -> top w

-- | An element of a @:@ chain.
element :: Witness -> SDoc
element w
  | isChain w = parens (top w)
  | otherwise = top w
