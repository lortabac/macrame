{-# LANGUAGE MonoLocalBinds #-}

-- | Expanding the uses of macros. Pure.
--
-- See Note [Expansion].
module Macrame.Internal.Expand
  ( -- * Tables
    Clause (..),
    Clauses (..),
    Table,
    ExpandEnv (..),
    clauseTable,
    bindingSpans,

    -- * Expanding
    Rewritten (..),
    expandModule,

    -- * Internal

    -- | Exported for the unit tests.
    Outcome (..),
    expandUse,
    normalise,
  )
where

import Control.Monad (ap, liftM)
import Data.Data (Data, gmapT)
import Data.Foldable (toList, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (eqT)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Hs (GhcPs, LHsDecl, LHsExpr, LHsType)
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name.Occurrence (occNameFS)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (RealSrcSpan, SrcSpan (..), unLoc)
import GHC.Unit.Module (Module)
import GHC.Utils.Outputable (ppr, text, (<+>))
import GHC.Utils.Panic (pprPanic)
import Macrame.Internal.Bodies (MacroBody (..))
import Macrame.Internal.Clause (Definition (..))
import Macrame.Internal.Diagnostic
  ( ArgumentNotAName (..),
    Diagnostic (..),
    Expansion (..),
    Frame (..),
    Global,
    NoMatchingMacroClause (..),
  )
import Macrame.Internal.Heads (MacroHeads (..))
import Macrame.Internal.Match (Bindings, matchHead)
import Macrame.Internal.Pattern (Head (..), Pattern)
import Macrame.Internal.Scope (Entity (..), toGlobal)
import Macrame.Internal.Signature (ReadyMacro (..))
import Macrame.Internal.Sort (MacroSort (..), Result (..))
import Macrame.Internal.Term
  ( Bound (..),
    Code (..),
    Hole (..),
    Identifier (..),
    Node (..),
    Piece (..),
    SiteKind (..),
    Sorted (..),
    Syntax (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    erase,
    noSyntaxInside,
    pprTerm,
    useWithArguments,
    useWithMacro,
  )
import Macrame.Internal.Walk
  ( Event (..),
    ExprUse (..),
    NameRole (..),
    TypeUse (..),
    What (..),
    exprUse,
    typeUse,
  )
import Macrame.Internal.Writer (asOneExpr, asOneType)

{- Note [Expansion]

Each outermost use is expanded on its own, as a root:

1. Its arguments are expanded first, each once, before matching. A use
   met in an argument is a root of its own: it was written in the
   module, not by the macro whose argument it is.
2. The first clause whose head matches the arguments is picked. None:
   NoMatchingMacroClause, even if coverage said complete: that would
   be a bug of the coverage check.
3. The body is instantiated: each head variable becomes the term it
   is bound to, as it is; each use in the body is expanded there, with
   the same rules; the rest of the body is copied.
4. The use's own metadata goes after the result's: metadata passes
   from one macro to the next. It is erased only when the whole
   outermost use is done.

Locations: the code a body gives carries the location of the root use.
The terms a head variable is bound to keep their own. So an error GHC
finds in generated code points at the use, and one in an argument
points into the argument. A use nested in an argument is its own root,
so its code carries its own location. Relocation is done while
instantiating: afterwards the two can't be told apart.

A name at a binder in code (a pattern variable, a function name, a
type variable binder) can't take a qualified name: ArgumentNotAName.
Other names in code (a constructor in a pattern, a field label, an
operator in backticks, a name quote) can.

Some uses can't be expanded yet: one of an imported macro, of a
declaration macro, or of a local macro with clauses that were not read.
Meeting one anywhere abandons the whole outermost use: it is left as
written, with no message, and GHC reports the expand it can't find.

Expansion has no limits yet: a macro that calls itself with no base
case loops.
-}

-- * Tables

-- | One clause of a macro.
data Clause = Clause {patterns :: [Pattern], body :: Term}

-- | The clauses of a macro, in order.
data Clauses = Clauses {macro :: Global, clauses :: NonEmpty Clause}

-- | The macros that can be expanded, by what their names refer to.
type Table = Map Entity Clauses

-- | What expansion needs from the module.
data ExpandEnv = ExpandEnv
  { table :: Table,
    -- | Where names bind, in the clause bodies: binders and top-level
    -- definitions, from the walk.
    binders :: Set RealSrcSpan
  }

-- | The table of a module's macros. Only macros that return a term:
-- declaration macros can't be expanded yet.
clauseTable :: Module -> [MacroBody] -> Table
clauseTable here bodies =
  Map.fromList
    [ (e, Clauses {macro = toGlobal e, clauses = NonEmpty.zipWith clause hs b.bodies})
    | b <- bodies,
      Returns _ <- [b.heads.macro.sort.result],
      let e = Entity here b.heads.macro.definition.name
          hs = b.heads.heads
    ]
  where
    clause h s = Clause {patterns = h.patterns, body = s.term}

-- | Where names bind: binders and top-level definitions, as the walk
-- reports them. Clause bodies are in the module, so their binders are
-- in it too.
bindingSpans :: [Event] -> Set RealSrcSpan
bindingSpans events =
  Set.fromList
    [ r
    | Event {what = NameEvent role n} <- events,
      binds role,
      RealSrcSpan r _ <- [getLocA n]
    ]
  where
    binds role = case role of
      Defines -> True
      Binds -> True
      _ -> False

-- * Expanding

-- | The declarations with the uses expanded, and the errors found.
data Rewritten = Rewritten {decls :: [LHsDecl GhcPs], diagnostics :: [Diagnostic]}

-- | Expand the outermost uses given, and put the results in the
-- declarations. A use whose result is declarations is left alone, as
-- is a use that can't be expanded. See Note [Expansion].
expandModule :: ExpandEnv -> [Sorted] -> [LHsDecl GhcPs] -> Rewritten
expandModule env uses ds =
  Rewritten
    { decls = rewrite replacements ds,
      diagnostics = [d | (_, Failed d) <- outcomes]
    }
  where
    outcomes = [(s.term, expandUse env s.term) | s <- uses, Returns _ <- [s.result]]
    replacements =
      Map.fromList
        [ (r, replacement t (erase x))
        | (t, Done x) <- outcomes,
          RealSrcSpan r _ <- [t.at]
        ]

-- * Rewriting

-- | A use's result, as syntax.
data Replacement
  = -- | For a use in an expression.
    AsExpr (LHsExpr GhcPs)
  | -- | For a use in a type.
    AsTy (LHsType GhcPs)

-- | The result of a use, written where the use was. Parenthesised
-- unless an atom, so any result stands as one term.
replacement :: Term -> Term -> Replacement
replacement t x = case t.node of
  Use u | AsType <- u.written -> maybe failed AsTy (asOneType x)
  _ -> maybe failed AsExpr (asOneExpr x)
  where
    failed = pprPanic "Macrame.Internal.Expand.replacement" (pprTerm x)

-- | Put the results in place of the uses, by the use's location. Any
-- other use is left as written, with what is inside it.
rewrite :: forall a. (Data a) => Map RealSrcSpan Replacement -> a -> a
rewrite rs x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = case exprUse x of
      Just u -> case lookupAt u.at of
        Just (AsExpr e) -> e
        _ -> x
      Nothing -> gmapT (rewrite rs) x
  | Just Refl <- eqT @a @(LHsType GhcPs) = case typeUse x of
      Just u -> case lookupAt u.at of
        Just (AsTy ty) -> ty
        _ -> x
      Nothing -> gmapT (rewrite rs) x
  | noSyntaxInside x = x
  | otherwise = gmapT (rewrite rs) x
  where
    lookupAt s = case s of
      RealSrcSpan r _ -> Map.lookup r rs
      UnhelpfulSpan _ -> Nothing

-- * Internal

-- | What a use expands to.
data Outcome
  = Done Term
  | -- | Something in it can't be expanded yet. See Note [Expansion].
    Abandoned
  | Failed Diagnostic

-- | Expand a use, as a root. See Note [Expansion].
expandUse :: ExpandEnv -> Term -> Outcome
expandUse env t = case run (root t) env Progress {frames = []} of
  (Right x, _) -> Done x
  (Left Unexpandable, _) -> Abandoned
  (Left (Stopped d), _) -> Failed d

-- | Join a @:@ chain whose tail became a list: @x : [a]@ is @[x, a]@,
-- and @x : (y : t)@ is @x : y : t@. Any other tail stays.
--
-- The tail's metadata is dropped: it belongs to the tail, which is
-- gone, as in matching @p : ps@.
normalise :: Term -> Term
normalise t = case t.node of
  ConsChain xs tl -> case tl.node of
    List ys -> t {node = List (toList xs ++ ys)}
    ConsChain ys tl' -> normalise t {node = ConsChain (xs <> ys) tl'}
    _ -> t
  _ -> t

-- | Why expansion stopped.
data Stop
  = -- | Something can't be expanded yet. See Note [Expansion].
    Unexpandable
  | Stopped Diagnostic

-- | What expansion carries along.
newtype Progress = Progress
  { -- | The uses being expanded, innermost first. The last is the root.
    frames :: [Frame]
  }

-- | Expansion: the environment, what it carries, and a way to stop.
newtype Expanding a = Expanding (ExpandEnv -> Progress -> (Either Stop a, Progress))

instance Functor Expanding where
  fmap = liftM

instance Applicative Expanding where
  pure x = Expanding (\_ p -> (Right x, p))
  (<*>) = ap

instance Monad Expanding where
  Expanding m >>= k = Expanding $ \e p -> case m e p of
    (Left s, p') -> (Left s, p')
    (Right x, p') -> run (k x) e p'

-- | Run expansion.
run :: Expanding a -> ExpandEnv -> Progress -> (Either Stop a, Progress)
run (Expanding m) = m

-- | The environment.
ask :: Expanding ExpandEnv
ask = Expanding (\e p -> (Right e, p))

-- | Stop expanding the outermost use.
stop :: Stop -> Expanding a
stop s = Expanding (\_ p -> (Left s, p))

-- | Run with the frames set, then put them back.
framed :: ([Frame] -> [Frame]) -> Expanding a -> Expanding a
framed f act = Expanding $ \e p -> case run act e p {frames = f p.frames} of
  (r, p') -> (r, p' {frames = p.frames})

-- | Expand inside a use met in a body.
withFrame :: Frame -> Expanding a -> Expanding a
withFrame f = framed (f :)

-- | Expand inside a root use.
atRoot :: Frame -> Expanding a -> Expanding a
atRoot f = framed (const [f])

-- | Where expansion is now, for an error.
chain :: Expanding Expansion
chain = Expanding $ \_ p -> case reverse p.frames of
  r : inner -> (Right Expansion {line = Nothing, inner = reverse inner, use = r}, p)
  [] -> pprPanic "Macrame.Internal.Expand.chain" (text "no use")

-- | A use, as a root: its arguments first, then the use.
root :: Term -> Expanding Term
root t = case t.node of
  Use u -> do
    ms <- traverse (onFields argument) t.metadata
    args <- traverse argument u.arguments
    apply atRoot t.at t {metadata = ms} (useWithArguments args u)
  _ -> argument t

-- | A term in an argument: each use in it is a root.
argument :: Term -> Expanding Term
argument t = case t.node of
  Use _ -> root t
  _ -> do
    ms <- traverse (onFields argument) t.metadata
    n <- parts argument t.node
    pure (normalise t {metadata = ms, node = n})

-- | Expand a use whose arguments are done: pick a clause and
-- instantiate its body. The code gets the location given.
apply ::
  (Frame -> Expanding Term -> Expanding Term) ->
  SrcSpan ->
  Term ->
  Use ->
  Expanding Term
apply enter at t u = do
  env <- ask
  case u.macro.referent >>= (`Map.lookup` env.table) of
    Nothing -> stop Unexpandable
    Just cs -> enter (Frame {macro = cs.macro, at = t.at}) $
      case firstMatch cs.clauses u.arguments of
        Nothing -> do
          e <- chain
          stop . Stopped . NoMatchingMacroClause $
            MkNoMatchingMacroClause {expansion = e, macro = cs.macro}
        Just (b, body) -> do
          r <- instantiate at b body
          pure r {metadata = r.metadata ++ t.metadata}

-- | The first clause that matches, and what it binds.
firstMatch :: NonEmpty Clause -> [Term] -> Maybe (Bindings, Term)
firstMatch cs args =
  listToMaybe [(b, c.body) | c <- toList cs, Just b <- [matchHead c.patterns args]]

-- | A body with its head variables replaced, its uses expanded and its
-- code at the location given. See Note [Expansion].
instantiate :: SrcSpan -> Bindings -> Term -> Expanding Term
instantiate at b t = do
  ms <- traverse (onFields go) t.metadata
  case t.node of
    -- The bound term as it is, with the variable's metadata after its
    -- own.
    Bound v -> do
      let x = bound b v
      pure x {metadata = x.metadata ++ ms}
    Use u -> do
      args <- traverse go u.arguments
      let u' = useWithArguments args (useWithMacro (macroOf u.macro) u)
      apply withFrame at t {metadata = ms} u'
    Code c -> do
      env <- ask
      traverse_ (notAName env) c.holes
      traverse_ notALine c.holes
      hs <- traverse (\h -> Hole h.site <$> go h.term) c.holes
      pure
        Term
          { at,
            metadata = ms,
            node = Code c {syntax = relocateSyntax at c.syntax, holes = hs}
          }
    n -> do
      n' <- parts go n
      pure (normalise Term {at, metadata = ms, node = moved n'})
  where
    go = instantiate at b
    moved n = case n of
      Ident i -> Ident (identifierAt at i)
      _ -> n
    -- A macro name that is a head variable becomes the name it is bound
    -- to, without metadata.
    macroOf i = case i.name of
      Unqual o
        | Just x <- Map.lookup (LexicalFastString (occNameFS o)) b -> case x.node of
            Ident j -> j
            _ -> pprPanic "Macrame.Internal.Expand.instantiate" (pprTerm x)
      _ -> i
    -- A line hole is only in a declaration body, and declaration macros
    -- are not in the table yet: this matters from when they are.
    notALine h = case h.site of
      LineSite -> stop Unexpandable
      _ -> pure ()
    notAName env h = case h.term.node of
      Bound v
        | binderSite env h,
          Ident i <- (bound b v).node,
          Qual {} <- i.name -> do
            e <- chain
            stop . Stopped . ArgumentNotAName $
              MkArgumentNotAName {expansion = e, name = i.name}
      _ -> pure ()

-- | Whether a hole is where a name binds. See Note [Expansion].
binderSite :: ExpandEnv -> Hole -> Bool
binderSite env h = case h.site of
  PatternSite -> True
  NameSite | RealSrcSpan r _ <- h.term.at -> Set.member r env.binders
  _ -> False

-- | The term a head variable is bound to.
bound :: Bindings -> Bound -> Term
bound b v = case Map.lookup (LexicalFastString (occNameFS (rdrNameOcc name))) b of
  Just x -> x
  Nothing -> pprPanic "Macrame.Internal.Expand.bound" (text "unbound:" <+> ppr name)
  where
    name = unLoc v.name

-- | The parts of a node, each changed. Metadata is apart.
parts :: (Applicative f) => (Term -> f Term) -> Node -> f Node
parts f n = case n of
  Ident _ -> pure n
  Lit _ -> pure n
  List xs -> List <$> traverse f xs
  Tuple a b cs -> Tuple <$> f a <*> f b <*> traverse f cs
  Unit -> pure n
  Annotated e ty -> Annotated <$> f e <*> f ty
  App g xs -> App <$> f g <*> traverse f xs
  TypeForm x -> TypeForm <$> f x
  -- Callers handle uses first.
  Use _ -> pprPanic "Macrame.Internal.Expand.parts" (text "a use")
  Bound _ -> pure n
  ConsChain xs tl -> ConsChain <$> traverse f xs <*> f tl
  Node tg xs -> Node tg <$> traverse f xs
  Code c -> (\hs -> Code c {holes = hs}) <$> traverse hole c.holes
  where
    hole h = Hole h.site <$> f h.term

-- | A piece of metadata with each field changed.
onFields :: (Applicative f) => (Term -> f Term) -> Piece -> f Piece
onFields f p = Piece p.tag <$> traverse f p.fields

-- | The identifier, at another location. Built in full: @at@ is also a
-- field of 'Term', so a record update would be ambiguous.
identifierAt :: SrcSpan -> Identifier -> Identifier
identifierAt at i =
  Identifier {name = i.name, at, writtenIn = i.writtenIn, referent = i.referent}

-- | Every location in some syntax, set to one.
relocateSyntax :: SrcSpan -> Syntax -> Syntax
relocateSyntax at s = case s of
  ExprSyntax e -> ExprSyntax (relocate at e)
  TySyntax t -> TySyntax (relocate at t)
  DeclsSyntax ds -> DeclsSyntax (relocate at ds)

-- | Every location inside, set to one.
relocate :: forall a. (Data a) => SrcSpan -> a -> a
relocate at x
  | Just Refl <- eqT @a @SrcSpan = at
  | noSyntaxInside x = x
  | otherwise = gmapT (relocate at) x
