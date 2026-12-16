{-# LANGUAGE MonoLocalBinds #-}

-- | Joining the equations of one function after expansion. Pure.
--
-- See Note [Regrouping equations].
module Macrame.Internal.Regroup
  ( -- * Origins
    Origin (..),
    Sourced (..),

    -- * Regrouping
    regroupDecls,
    regroupBinds,

    -- * Signatures between bindings
    markApart,
    isApart,
    withoutApart,
  )
where

import Data.Data (Data, gmapT)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Data.FastString (fsLit)
import GHC.Hs
  ( GhcPs,
    HsBindLR (..),
    HsDecl (..),
    HsExpr (..),
    LHsBind,
    LHsBinds,
    LHsDecl,
    MatchGroup (..),
  )
import GHC.Parser.Annotation (getLocA, locA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence (mkVarOccFS, occNameString)
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SrcLoc
  ( GenLocated (..),
    SrcSpan,
    combineSrcSpans,
    leftmost_smallest,
    unLoc,
  )
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Compat (bindsFromList, bindsList, matchPats, mkStubBind)

{- Note [Regrouping equations]

GHC's parser joins adjacent equations of one function into one
binding (getMonoBind). Expansion can put equations side by side that
the parser never saw together: two uses next to each other, or a use
next to a hand-written equation. So after expansion they are joined
again, as the parser does, with one more rule: two equations are
joined only if at least one of them was generated. Two hand-written
equations that end up side by side, because what stood between them
expanded to nothing, stay apart, and GHC reports them. Every equation
a macro outputs counts as generated, also one written by hand in its
body.

As in the parser:

- the equations must be of the same name;
- a binding whose first equation has no arguments is not joined with
  the next one (GHC then reports a duplicate, as without macros);
- a doc comment between two equations that are joined is dropped. One
  before an equation that is not joined stays.

The joined binding keeps the first binding's name, and spans both.
Each equation keeps its own location.

The core works on bindings, through a view of each element, so it can
serve any list that holds bindings.

Bindings (a let, a where, a class or instance body) keep their
signatures and pragmas in a list apart, and by the time the writer
joins them every location in the code is the use's. So when code is
read, each place where a signature or a pragma stands between two
bindings gets a marker binding, named Apart% (% can't be written in
source). An associated type or data instance in a class or instance
body keeps bindings apart too, as in GHC's parser; a doc comment
doesn't. A marker stops a join, like a signature in a list of
declarations, and is dropped after joining. As in declarations, every
binding counts as generated. A marker counts no node toward the size
limit, and is left out of the text of code.
-}

-- | Where a declaration comes from.
data Origin
  = -- | In the module's source, outside any macro.
    Written
  | -- | Output of a macro, also when written by hand in its body.
    Generated
  deriving (Eq)

-- | Something, and where it comes from.
data Sourced a = Sourced
  { -- | Where it comes from.
    origin :: Origin,
    -- | The thing itself.
    item :: a
  }

-- | What an element is, for regrouping.
data View a
  = -- | A binding, and a way to put it back.
    Equation (LHsBind GhcPs) (LHsBind GhcPs -> a)
  | Doc
  | Other

-- | Join the equations of declarations. See Note [Regrouping equations].
regroupDecls :: [Sourced (LHsDecl GhcPs)] -> [LHsDecl GhcPs]
regroupDecls = regroup declView
  where
    declView (L l d) = case d of
      ValD x b -> Equation (L l b) (\(L l' b') -> L l' (ValD x b'))
      DocD {} -> Doc
      _ -> Other

-- | Join the equations of bindings: a class or instance body, a let or
-- a where. All of them are a macro's output. The markers stop a join,
-- and are dropped. See Note [Regrouping equations].
regroupBinds :: [LHsBind GhcPs] -> [LHsBind GhcPs]
regroupBinds =
  filter (not . isApart) . regroup view . map (Sourced Generated)
  where
    view b
      | isApart b = Other
      | otherwise = Equation b id

-- | The bindings, with a marker before each one that follows something
-- that keeps it apart, given by its span: a signature, a pragma, an
-- associated type or data instance. Bindings and spans are real, from
-- the source. See Note [Regrouping equations].
markApart :: [LHsBind GhcPs] -> [SrcSpan] -> [LHsBind GhcPs]
markApart bs others = case bs of
  [] -> []
  first : rest -> first : concat (zipWith marked (first : rest) rest)
  where
    marked before b
      | any (between (getLocA before) (getLocA b)) others = [apart (getLocA b), b]
      | otherwise = [b]
    between a b s = after a s && after s b
    after a b = leftmost_smallest a b == LT

-- | A marker: a binding of no arguments named Apart%.
apart :: SrcSpan -> LHsBind GhcPs
apart at = L l (mkStubBind name (L l (HsVar noExtField name)))
  where
    l = noAnnSrcSpan at
    name = L (noAnnSrcSpan at) (Unqual (mkVarOccFS (fsLit apartName)))

-- | The same syntax, with no marker anywhere.
withoutApart :: forall a. (Data a) => a -> a
withoutApart x
  | Just Refl <- eqT @a @(LHsBinds GhcPs) =
      bindsFromList (map withoutApart (filter (not . isApart) (bindsList x)))
  | Just (_ :: SrcSpan) <- cast x = x
  | Just (_ :: RdrName) <- cast x = x
  | otherwise = gmapT withoutApart x

-- | Whether a binding is a marker.
isApart :: LHsBind GhcPs -> Bool
isApart b = case unLoc b of
  FunBind {fun_id = L _ (Unqual o)} -> occNameString o == apartName
  _ -> False

apartName :: String
apartName = "Apart%"

-- | A binding being built: the binding, the origin of its last
-- equation, the way to put it back, and the docs met since.
data Building a = Building
  { bind :: LHsBind GhcPs,
    latest :: Origin,
    back :: LHsBind GhcPs -> a,
    docs :: [a]
  }

-- | Join the equations, through a view. See Note [Regrouping equations].
regroup :: (a -> View a) -> [Sourced a] -> [a]
regroup view = go Nothing
  where
    go building xs = case xs of
      [] -> done building
      x : rest -> case (building, view x.item) of
        (Just b, Equation e k)
          | Generated `elem` [b.latest, x.origin],
            Just joined <- joinBinds b.bind e ->
              go (Just b {bind = joined, latest = x.origin, docs = []}) rest
          | otherwise -> done building ++ go (start x e k) rest
        (Just b, Doc) -> go (Just b {docs = b.docs ++ [x.item]}) rest
        (Just _, Other) -> done building ++ x.item : go Nothing rest
        (Nothing, Equation e k) -> go (start x e k) rest
        (Nothing, _) -> x.item : go Nothing rest
    start x e k = Just Building {bind = e, latest = x.origin, back = k, docs = []}
    done building = case building of
      Nothing -> []
      Just b -> b.back b.bind : b.docs

-- | Two bindings of one function as one, if the parser would join them.
joinBinds :: LHsBind GhcPs -> LHsBind GhcPs -> Maybe (LHsBind GhcPs)
joinBinds (L l1 b1) (L l2 b2) = case (b1, b2) of
  ( FunBind {fun_id = n1, fun_matches = MG x (L ml ms1)},
    FunBind {fun_id = n2, fun_matches = MG _ (L _ ms2)}
    )
      | unLoc n1 == unLoc n2,
        m : _ <- ms1,
        not (null (matchPats (unLoc m))) ->
          Just
            ( L
                (noAnnSrcSpan (combineSrcSpans (locA l1) (locA l2)))
                b1 {fun_matches = MG x (L ml (ms1 ++ ms2))}
            )
  _ -> Nothing
