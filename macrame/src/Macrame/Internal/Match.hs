-- | Matching the patterns of a head against terms. Pure.
--
-- See Note [Matching].
module Macrame.Internal.Match
  ( -- * Matching
    Bindings,
    matchHead,
    match,
  )
where

import Control.Monad (foldM)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import GHC.Data.FastString (LexicalFastString)
import Macrame.Internal.Pattern
  ( Annotation (..),
    Form (..),
    Pattern (..),
    PiecePattern (..),
    Variable,
    spelling,
  )
import Macrame.Internal.Term
  ( Identifier (..),
    Node (..),
    Piece (..),
    TagRef (..),
    Term (..),
    identical,
    sameLiteral,
    sameName,
  )

{- Note [Matching]

A pattern matches a term, or not. Matching gives a term for each
variable.

Metadata is transparent: the forms look at the term's node only. A
variable takes the whole term, metadata included, so (x :@ A) against
v :@ A :@ B binds x to v :@ A :@ B.

Each piece of a pattern (q in p :@ q) takes the first piece of the
term with the same tag whose fields match, in source order. It sticks
to it: if something later fails, matching fails, with no retry on
another piece.

The tail of p : ps is a new list term, at the list's span, without the
list's metadata: that belongs to the list, not to its parts.

A variable bound twice (a repeated variable, or x@p with x already
bound) needs the same term both times, as 'identical' says. So does
the type side of (a :: t) (b :: t).

A pattern at a shape matches only a Node: the readers of terms never
make one, the reading against sorts does.

Tests compare as written: literals by their text, names by qualifier
and spelling. Just does not match Data.Maybe.Just.
-}

-- | What each variable of a head is bound to, by spelling.
type Bindings = Map LexicalFastString Term

-- | Match the patterns of a head against the arguments, left to right.
-- Nothing if the numbers differ.
matchHead :: [Pattern] -> [Term] -> Maybe Bindings
matchHead = all2 Map.empty

-- | Match one pattern, with the bindings so far. See Note [Matching].
match :: Bindings -> Pattern -> Term -> Maybe Bindings
match b p t = case p.form of
  Wild -> Just b
  Var v -> bind b v t
  As v x -> match b x t >>= \b' -> bind b' v t
  Tagged x qs -> match b x t >>= \b' -> foldM (piece t.metadata) b' qs
  ListOf xs -> case t.node of
    List ts -> all2 b xs ts
    _ -> Nothing
  Cons x xs -> case t.node of
    List (h : rest) ->
      match b x h >>= \b' ->
        match b' xs Term {at = t.at, metadata = [], node = List rest}
    _ -> Nothing
  TupleOf x y zs -> case t.node of
    Tuple u v ws -> all2 b (x : y : zs) (u : v : ws)
    _ -> Nothing
  UnitOf -> case t.node of
    Unit -> Just b
    _ -> Nothing
  AnnotatedBy x a -> case t.node of
    Annotated e ty ->
      match b x e >>= \b' -> case a of
        TypeVar v -> bind b' v ty
        TypeWild -> Just b'
    _ -> Nothing
  NodeOf tag xs -> case t.node of
    Node ref ts | ref.constructor == tag.constructor -> all2 b xs ts
    _ -> Nothing
  LitOf l -> case t.node of
    Lit l' | sameLiteral l l' -> Just b
    _ -> Nothing
  ConOf c [] -> case t.node of
    Ident i | sameName c.name i.name -> Just b
    _ -> Nothing
  ConOf c xs -> case t.node of
    App f args
      | Ident i <- f.node,
        null f.metadata,
        sameName c.name i.name ->
          all2 b xs (NonEmpty.toList args)
    _ -> Nothing

-- | Bind a variable. One already bound needs the same term.
bind :: Bindings -> Variable -> Term -> Maybe Bindings
bind b v t = case Map.lookup k b of
  Nothing -> Just (Map.insert k t b)
  Just t'
    | identical t' t -> Just b
    | otherwise -> Nothing
  where
    k = spelling v

-- | Match a piece of a pattern against the first piece of the term
-- that fits. See Note [Matching].
piece :: [Piece] -> Bindings -> PiecePattern -> Maybe Bindings
piece pieces b q =
  listToMaybe
    (mapMaybe fits [x | x <- pieces, x.tag.constructor == q.tag.constructor])
  where
    fits x = all2 b q.fields x.fields

-- | Match patterns against terms pairwise. Nothing if the numbers
-- differ.
all2 :: Bindings -> [Pattern] -> [Term] -> Maybe Bindings
all2 b ps ts
  | length ps == length ts = foldM (\acc (p, t) -> match acc p t) b (zip ps ts)
  | otherwise = Nothing
