-- | Spreading suspension: a macro whose clauses expand or name a
-- suspended macro is suspended too.
--
-- See Note [Suspension] in "Macrame.Internal.Signature".
module Macrame.Internal.Suspend
  ( -- * Spreading
    Edge (..),
    closure,
    clauseEdges,
    heldUses,
    useName,
  )
where

import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Name.Occurrence (OccName, occNameFS)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (SrcSpan, isSubspanOf, unLoc)
import Macrame.Internal.Clause (Clause (..), Group (..), Signature (..))
import Macrame.Internal.Walk
  ( Context (..),
    Event (..),
    ExprUse (..),
    NameRole (..),
    Owner (..),
    Region (..),
    TypeUse (..),
    Use (..),
    What (..),
  )

-- | One macro's clauses expand or name another macro.
data Edge = Edge
  { -- | The macro whose clauses do it.
    from :: OccName,
    -- | The macro expanded or named.
    to :: OccName
  }
  deriving (Eq, Ord)

-- | The suspended macros: the seeds, every macro with an edge to one,
-- and so on.
closure :: Set OccName -> [Edge] -> Set OccName
closure seeds edges = go seeds (Set.toList seeds)
  where
    into = Map.fromListWith (<>) [(e.to, Set.singleton e.from) | e <- edges]
    go done todo = case todo of
      [] -> done
      m : rest ->
        let new = Set.difference (Map.findWithDefault mempty m into) done
         in go (Set.union done new) (Set.toList new ++ rest)

-- | The edges the walk finds in the clauses of each group.
--
-- The first argument looks up the local macro a name stands for. The
-- span picks the scope: names resolve where the macro's signature is.
-- The set has the macros whose bodies were all checked.
--
-- Only events in the body or @where@ part of a clause count:
--
-- - after @expand@, any name gives an edge, except one spelled like a
--   head, @where@ or loop binder of the clause;
-- - in a macro not in the set, a plain name gives an edge too, except
--   one spelled like any binder of the clause. This may count too much
--   (a macro's stub used as a value), but that only hides errors of a
--   macro that has errors already, or is not checked.
--
-- In a checked body, macros passed by name are found by the check.
clauseEdges ::
  (SrcSpan -> LocatedN RdrName -> Maybe OccName) ->
  Set OccName ->
  [Group] ->
  [Event] ->
  [Edge]
clauseEdges resolve checked groups events =
  [e | g <- groups, c <- toList g.clauses, e <- clause g c]
  where
    byOwner =
      Map.fromListWith
        (flip (++))
        [(o, [ev]) | ev <- events, InClausesOf o <- [ev.context.owner]]
    clause g c =
      [ Edge g.name m
      | f <- found,
        inBody f.region,
        not (bound f),
        Just m <- [resolve at f.name]
      ]
      where
        at = maybe c.at (.at) g.signature
        unchecked = not (Set.member g.name checked)
        mine =
          [ ev
          | ev <- Map.findWithDefault [] g.name byOwner,
            Just s <- [spanOf ev],
            s `isSubspanOf` c.at
          ]
        found =
          [ Found {region = ev.context.region, name = n, kind = k}
          | ev <- mine,
            (n, k) <- case ev.what of
              NameEvent ExprOccurrence n -> [(n, Plain) | unchecked]
              NameEvent TypeOccurrence n -> [(n, Plain) | unchecked]
              _ -> [(n, AfterExpand) | Just n <- [useName ev]]
          ]
        binders =
          [ Binder {region = ev.context.region, role, spelling = spelling n}
          | ev <- mine,
            NameEvent role n <- [ev.what],
            binding role
          ]
        allBinders = Set.fromList (map (.spelling) binders)
        useBinders = Set.fromList [x.spelling | x <- binders, afterExpand x]
        bound f = case unLoc f.name of
          Unqual _ -> Set.member (spelling f.name) $ case f.kind of
            AfterExpand -> useBinders
            Plain -> allBinders
          _ -> False
    -- The where part counts too: a name expression word spelled like a
    -- local macro gives a false edge, only while the macro is unchecked.
    inBody r = case r of
      ClauseBody -> True
      ClauseWhere -> True
      _ -> False
    binding role = case role of
      Binds -> True
      LoopBinds -> True
      _ -> False
    -- Binders a name after expand can stand for: those of the head,
    -- of the where part and of loops.
    afterExpand x = case (x.role, x.region) of
      (LoopBinds, _) -> True
      (_, ClauseHead) -> True
      (_, ClauseWhere) -> True
      _ -> False

-- | A binder met in a clause.
data Binder = Binder {region :: Region, role :: NameRole, spelling :: LexicalFastString}

-- | A name met in a clause, that may give an edge.
data Found = Found {region :: Region, name :: LocatedN RdrName, kind :: NameKind}

-- | Where a name is written.
data NameKind = AfterExpand | Plain

-- | The spans of the outermost uses that expand or name a macro of
-- the set: as their own macro, in a nested use, or anywhere in their
-- arguments. Each name resolves where it is written.
--
-- A plain name counts too, even when it is not passed by name: this
-- may hold a use too many, but only while GHC fails on that macro.
heldUses ::
  (SrcSpan -> LocatedN RdrName -> Maybe OccName) -> Set OccName -> [Event] -> [SrcSpan]
heldUses resolve final events =
  nub
    [ o.at
    | e <- events,
      InUse o <- [e.context.owner],
      Just n <- [useName e <|> plainName e],
      Just m <- [resolve (getLocA n) n],
      Set.member m final
    ]
  where
    plainName e = case e.what of
      NameEvent ExprOccurrence n -> Just n
      NameEvent TypeOccurrence n -> Just n
      _ -> Nothing

-- | The macro name of a use event.
useName :: Event -> Maybe (LocatedN RdrName)
useName e = case e.what of
  ExprUseEvent u -> Just u.macro
  TypeUseEvent u -> Just u.macro
  _ -> Nothing

-- | Where an event is.
spanOf :: Event -> Maybe SrcSpan
spanOf e = case e.what of
  NameEvent _ n -> Just (getLocA n)
  ExprUseEvent u -> Just u.at
  TypeUseEvent u -> Just u.at
  _ -> Nothing

-- | How a name is written, without its namespace.
spelling :: LocatedN RdrName -> LexicalFastString
spelling = LexicalFastString . occNameFS . rdrNameOcc . unLoc
