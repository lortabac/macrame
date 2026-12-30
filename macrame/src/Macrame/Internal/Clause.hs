-- | Find the @macro@ clauses of a module, group them per macro, check
-- their form, and swap them for stubs.
--
-- See Note [Clause sequences] and Note [Groups and suspension].
module Macrame.Internal.Clause
  ( -- * Clauses
    Clause (..),
    Rhs (..),
    Body (..),
    bodyKind,
    Signature (..),

    -- * Groups
    Group (..),
    Status (..),
    Definition (..),
    Equation (..),
    Collection (..),
    collect,
    equationOf,
    spellingsIn,
    bodySpellingsOutsideLoopLets,

    -- * Loops
    Comprehension (..),
    exprEach,
    eachApplied,
    eachEquation,
    eachAlternative,
    eachPattern,
    eachSignature,
    spellingsOutsideLoopLets,
    spellingsInside,

    -- * Heads
    BadHead (..),
    clauseHead,
    keywordOf,
    loopWordOf,
    clauseBlock,
    isClauseBlock,
    wholeBodyQuotation,

    -- * Source text
    sourceText,
    snippet,
  )
where

import Data.Data (Data, gmapQ)
import Data.List.NonEmpty (NonEmpty (..), appendList, nonEmpty, (<|))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust)
import Data.Semigroup (sconcat)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Typeable (cast)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Data.Strict qualified as Strict
import GHC.Hs
  ( DocDecl (..),
    ExprLStmt,
    GRHS (..),
    GRHSs (..),
    GhcPs,
    HsBindLR (..),
    HsDecl (..),
    HsDoFlavour (..),
    HsExpr (..),
    HsLamVariant (..),
    HsLocalBinds,
    HsMatchContext (..),
    HsQuote (..),
    HsWildCardBndrs (..),
    LHsDecl,
    LHsExpr,
    LHsSigWcType,
    LHsType,
    LMatch,
    LPat,
    Match (..),
    MatchGroup (..),
    Pat (..),
    Sig (..),
    StmtLR (..),
  )
import GHC.Parser.Annotation (LocatedN, getLocA, locA, noAnnSrcSpan)
import GHC.Types.Fixity (LexicalFixity (..))
import GHC.Types.Name.Occurrence
  ( OccEnv,
    OccName,
    elemOccSet,
    emptyOccEnv,
    emptyOccSet,
    extendOccEnv_Acc,
    extendOccSet,
    isSymOcc,
    isTvOcc,
    isVarOcc,
    lookupOccEnv,
    occNameFS,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
  ( BufPos (..),
    BufSpan (..),
    GenLocated (..),
    SrcSpan (..),
    unLoc,
  )
import GHC.Utils.Outputable (SDoc, showPprUnsafe)
import Macrame.Internal.Compat
  ( ConArgs (..),
    conPatArgs,
    matchPats,
    rhsList,
    withConPat,
  )
import Macrame.Internal.Diagnostic
import Macrame.Internal.Stub (stub)
import Macrame.Internal.Term (noSyntaxInside)

{- Note [Clause sequences]

A macro clause is a top-level equation of the function 'macro':

  macro swap (a, b) = (b, a)

The first pattern is the macro's name, the rest are its patterns. The
parser joins adjacent equations of 'macro' into one FunBind (a clause
block), but not always: an equation with no patterns starts its own.

A sequence is a series of clause blocks with only doc comments between
them. It starts and ends with a clause block. Inside a sequence, a run
is a stretch of clauses with the same name, one after another. Clauses
with a bad head belong to no run and don't break one.

A macro's clauses must be one run: all next to each other, with no
other declaration or other macro's clause between them. Each run after
the first gives a DiscontiguousMacroClauses, and the other checks of
that macro (arity, kinds) are skipped: they would only repeat the same
mistake.

The clause blocks are removed. With -haddock, the doc comments that
belong to clauses go too: a "-- |" right before a sequence or between
its blocks, and a "-- ^" between its blocks or right after it. Every
other doc comment stays, so a "-- |" after a sequence still documents
the next declaration. Each macro with a signature gets a stub right
after its first signature (see Note [Stubs] in "Macrame.Internal.Stub").
-}

{- Note [Groups and suspension]

Each macro name gets a Group with its signature, its clauses and the
problems of their shape: heads, guards, arity, kinds, blocks, a missing
signature. A Group is Checked when it has none of these, and Broken
otherwise. Problems that belong to no macro (a clause with no usable
name) are stray.

Checked does not mean the clauses have no error at all. The walk finds
other problems inside clauses (quotations, misplaced expand, reserved
names) and tags them with the owner InClausesOf (see Note [The walk] in
"Macrame.Internal.Walk"). A pass that wants to suspend a macro must
look at both: its group's status and the diagnostics it owns.

Later passes can then stop working on one macro without stopping the
whole module: they drop what the macro owns, and keep the stub, so GHC
still knows the name. A macro whose signature names something the
plugin can't find is suspended this way: see Note [Suspension] in
"Macrame.Internal.Signature".
-}

-- | One equation of 'macro'.
data Clause = Clause
  { -- | The macro's name: the first pattern.
    name :: LocatedN RdrName,
    -- | The patterns after the name.
    patterns :: [LPat GhcPs],
    rhs :: Rhs,
    -- | The @where@ part.
    binds :: HsLocalBinds GhcPs,
    -- | The whole equation. Its 'GHC.Types.SrcLoc.BufSpan' gives the
    -- clause's source text.
    at :: SrcSpan
  }

-- | The right side of a clause.
data Rhs = Unguarded Body | Guarded

-- | A clause body, by its form.
data Body
  = ExprBody (LHsExpr GhcPs)
  | -- | A whole @[d| ... |]@: its span and its declarations.
    DeclsBody SrcSpan [LHsDecl GhcPs]
  | -- | A whole @[t| ... |]@: its span and its type.
    TyBody SrcSpan (LHsType GhcPs)

-- | The kind of a body.
bodyKind :: Body -> BodyKind
bodyKind b = case b of
  ExprBody _ -> ExpressionBody
  DeclsBody _ _ -> DeclarationsBody
  TyBody _ _ -> TypeBody

-- | A top-level signature of a macro.
data Signature = Signature
  { -- | The macro's name, where the signature writes it.
    name :: LocatedN RdrName,
    -- | The type, as written after @::@.
    written :: LHsSigWcType GhcPs,
    -- | The whole signature.
    at :: SrcSpan
  }

-- | Everything about one macro name. See Note [Groups and suspension].
data Group = Group
  { name :: OccName,
    -- | The first top-level signature of the name, if any.
    signature :: Maybe Signature,
    -- | In the order of the module.
    clauses :: NonEmpty Clause,
    status :: Status
  }

-- | Whether the clauses of a macro have the right shape. Errors inside
-- the clauses are not counted here. See Note [Groups and suspension].
data Status = Checked Definition | Broken (NonEmpty Diagnostic)

-- | A macro with no problems. 'arity' and 'kind' agree with every
-- equation.
data Definition = Definition
  { name :: OccName,
    signature :: Signature,
    -- | The number of patterns of each equation.
    arity :: Int,
    -- | The kind of the body of each equation.
    kind :: BodyKind,
    -- | In the order of the module.
    equations :: NonEmpty Equation
  }

-- | A clause of a checked macro.
data Equation = Equation
  { patterns :: [LPat GhcPs],
    body :: Body,
    binds :: HsLocalBinds GhcPs,
    at :: SrcSpan
  }

-- | What 'collect' found.
data Collection = Collection
  { -- | In the order of their first clause.
    groups :: [Group],
    -- | Problems of clauses that belong to no macro.
    stray :: [Diagnostic],
    -- | The declarations without clauses, with stubs.
    decls :: [LHsDecl GhcPs]
  }

-- | Why a clause has no usable name.
data BadHead
  = -- | Infix, no patterns, or a first pattern that is not a bare
    -- unqualified lowercase variable.
    NoName
  | KeywordName Keyword
  | -- | @each@ or @spread@.
    LoopName LoopWord

-- | Which keyword a name is. Only an unqualified name in the variable
-- or type variable namespace is one.
keywordOf :: RdrName -> Maybe Keyword
keywordOf n = case n of
  Unqual o | isVarOcc o || isTvOcc o -> case occNameString o of
    "macro" -> Just MacroWord
    "expand" -> Just ExpandWord
    _ -> Nothing
  _ -> Nothing

-- | Which loop word a name is: @each@, @spread@, @Each@ or @Spread@,
-- unqualified, in any namespace.
loopWordOf :: RdrName -> Maybe LoopWord
loopWordOf n = case n of
  Unqual o -> case occNameString o of
    "each" -> Just Each
    "spread" -> Just Spread
    "Each" -> Just EachCon
    "Spread" -> Just SpreadCon
    _ -> Nothing
  _ -> Nothing

-- | The equations of a clause block: a top-level FunBind of 'macro'.
clauseBlock :: LHsDecl GhcPs -> Maybe [LMatch GhcPs (LHsExpr GhcPs)]
clauseBlock d = case unLoc d of
  ValD _ FunBind {fun_id = L _ n, fun_matches = MG {mg_alts = L _ ms}}
    | Just MacroWord <- keywordOf n -> Just ms
  _ -> Nothing

-- | Whether a declaration is a clause block.
isClauseBlock :: LHsDecl GhcPs -> Bool
isClauseBlock = isJust . clauseBlock

-- | The macro name of a clause.
clauseHead :: LMatch GhcPs (LHsExpr GhcPs) -> Either BadHead (LocatedN RdrName)
clauseHead (L _ m) = case (m.m_ctxt, matchPats m) of
  (FunRhs {mc_fixity = Infix}, _) -> Left NoName
  (_, L _ (VarPat _ n@(L _ r@(Unqual o))) : _)
    | Just k <- keywordOf r -> Left (KeywordName k)
    | occNameString o == "each" -> Left (LoopName Each)
    | occNameString o == "spread" -> Left (LoopName Spread)
    | not (isSymOcc o) -> Right n
  _ -> Left NoName

-- | A body that is exactly a @[d| ... |]@ or @[t| ... |]@, with no
-- parentheses.
wholeBodyQuotation :: LHsExpr GhcPs -> Maybe Body
wholeBodyQuotation (L l e) = case e of
  HsUntypedBracket _ (DecBrL _ ds) -> Just (DeclsBody (locA l) ds)
  HsUntypedBracket _ (TypBr _ t) -> Just (TyBody (locA l) t)
  _ -> Nothing

-- | The text of a span, cut from the module's source. The source is
-- the decoded buffer the parser read. The span's 'BufSpan' holds the
-- offsets of its start and end in that buffer, in characters. Nothing
-- if the span has no 'BufSpan'.
sourceText :: Maybe String -> SrcSpan -> Maybe String
sourceText source s = case (source, s) of
  (Just t, RealSrcSpan _ (Strict.Just (BufSpan (BufPos a) (BufPos b)))) ->
    Just (take (b - a) (drop a t))
  _ -> Nothing

-- | Some code for a message: its source on one line, cut after 40
-- characters. Without the source, the printed form.
snippet :: Maybe String -> SrcSpan -> SDoc -> String
snippet source s printed = cut (unwords (words raw))
  where
    raw = fromMaybe (showPprUnsafe printed) (sourceText source s)
    cut t
      | length t > 40 = take 40 t ++ "..."
      | otherwise = t

-- Collecting

-- | A top-level declaration, as 'collect' sees it.
data Item
  = Block [LMatch GhcPs (LHsExpr GhcPs)]
  | Doc (DocDecl GhcPs)
  | Other

item :: LHsDecl GhcPs -> Item
item d = case clauseBlock d of
  Just ms -> Block ms
  Nothing -> case unLoc d of
    DocD _ doc -> Doc doc
    _ -> Other

-- | Where a declaration stands relative to the sequences.
data Spot
  = -- | A clause block: dropped.
    InBlock
  | -- | A doc comment between two blocks of a sequence.
    Between
  | -- | A doc comment right before a sequence.
    Before
  | -- | A doc comment right after a sequence.
    After
  | Elsewhere

-- | The spot of each declaration. See Note [Clause sequences].
spots :: [Item] -> [Spot]
spots items =
  zipWith3 spot items (scanl seenBlock False items) (scanr seenBlock' False items)
  where
    -- Whether a block comes before (or after) a declaration with only
    -- doc comments in between.
    seenBlock acc i = case i of
      Block _ -> True
      Doc _ -> acc
      Other -> False
    seenBlock' i acc = seenBlock acc i
    spot i before after = case i of
      Block _ -> InBlock
      Other -> Elsewhere
      Doc _
        | before && after -> Between
        | after -> Before
        | before -> After
        | otherwise -> Elsewhere

-- | Whether a doc comment in a spot is dropped.
dropsDoc :: Spot -> DocDecl GhcPs -> Bool
dropsDoc s doc = case (s, doc) of
  (Between, DocCommentNext _) -> True
  (Between, DocCommentPrev _) -> True
  (Before, DocCommentNext _) -> True
  (After, DocCommentPrev _) -> True
  _ -> False

-- | A clause in a sequence, or the problem with its head.
data Entry = Good Clause | Bad Diagnostic

-- | Read one equation of 'macro'.
entry :: LMatch GhcPs (LHsExpr GhcPs) -> Entry
entry lm@(L l m) = case clauseHead lm of
  Left NoName -> Bad (MalformedMacroHead (MkMalformedMacroHead at NoMacroName))
  Left (KeywordName k) ->
    Bad (ReservedName (MkReservedName (nameSpan lm) (KeywordMisused k NamedMacro)))
  Left (LoopName w) ->
    Bad (ReservedName (MkReservedName (nameSpan lm) (LoopWordMisused w LoopNamedMacro)))
  Right n ->
    Good
      Clause
        { name = n,
          patterns = drop 1 (matchPats m),
          rhs = case rhsList m.m_grhss of
            [L _ (GRHS _ [] e)] -> Unguarded (bodyOf e)
            _ -> Guarded,
          binds = m.m_grhss.grhssLocalBinds,
          at
        }
  where
    at = locA l
    bodyOf e = fromMaybe (ExprBody e) (wholeBodyQuotation e)

-- | A clause of a block as an equation. Nothing if the clause is bad:
-- no usable name, or guards.
equationOf :: LMatch GhcPs (LHsExpr GhcPs) -> Maybe Equation
equationOf lm = case entry lm of
  Good c -> case equation (unLoc c.name) c of
    Right eq -> Just eq
    Left _ -> Nothing
  Bad _ -> Nothing

-- | The unqualified names in a body, by spelling, binders included.
spellingsIn :: Body -> Set LexicalFastString
spellingsIn b =
  Set.fromList
    [LexicalFastString (occNameFS o) | L _ (Unqual o) <- bodyNames b]

-- | 'spellingsOutsideLoopLets' of a body.
bodySpellingsOutsideLoopLets :: Body -> Set LexicalFastString
bodySpellingsOutsideLoopLets b = case b of
  ExprBody e -> spellingsOutsideLoopLets e
  TyBody _ t -> spellingsOutsideLoopLets t
  DeclsBody _ ds -> spellingsOutsideLoopLets ds

-- | Every name in a body.
bodyNames :: Body -> [LocatedN RdrName]
bodyNames b = case b of
  ExprBody e -> namesIn e
  TyBody _ t -> namesIn t
  DeclsBody _ ds -> namesIn ds

-- | Every name inside.
namesIn :: (Data a) => a -> [LocatedN RdrName]
namesIn x = case cast x of
  Just n -> [n]
  Nothing
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ namesIn x)

-- Loops

-- | @each [ e | quals ]@: the word @each@, bare and unqualified, applied
-- to a list or monad comprehension with no parentheses.
data Comprehension = Comprehension
  { -- | The word @each@.
    word :: SrcSpan,
    -- | The whole form.
    at :: SrcSpan,
    qualifiers :: [ExprLStmt GhcPs],
    element :: LHsExpr GhcPs
  }

-- | A comprehension loop, if the expression is one.
exprEach :: LHsExpr GhcPs -> Maybe Comprehension
exprEach le = case unLoc le of
  HsApp _ _ (L _ (HsDo _ flavour (L _ stmts)))
    | Just word <- eachApplied le,
      isComprehension flavour,
      L _ (LastStmt _ e _ _) : before <- reverse stmts ->
        Just
          Comprehension
            { word,
              at = getLocA le,
              qualifiers = reverse before,
              element = e
            }
  _ -> Nothing
  where
    isComprehension flavour = case flavour of
      ListComp -> True
      MonadComp -> True
      _ -> False

-- | The word, if the expression is @each@ (bare, unqualified, with no
-- parentheses) applied to something.
eachApplied :: LHsExpr GhcPs -> Maybe SrcSpan
eachApplied le = case unLoc le of
  HsApp _ (L _ (HsVar _ (L l r))) _ | Just Each <- loopWordOf r -> Just (locA l)
  _ -> Nothing

-- | The equations of a binding of @each@: each one is a loop.
eachEquation :: HsBindLR GhcPs GhcPs -> Maybe [LMatch GhcPs (LHsExpr GhcPs)]
eachEquation b = case b of
  FunBind {fun_id = L _ r, fun_matches = MG {mg_alts = L _ ms}}
    | Just Each <- loopWordOf r -> Just ms
  _ -> Nothing

-- | The pattern @Each p ...@ of a @case@ or @\case@ alternative whose
-- only pattern, parentheses taken off, is @Each@ applied to some
-- patterns: the alternative is a loop.
eachAlternative :: Match GhcPs (LHsExpr GhcPs) -> Maybe (LPat GhcPs)
eachAlternative m = case (m.m_ctxt, matchPats m) of
  (CaseAlt, [p]) -> each p
  (LamAlt LamCase, [p]) -> each p
  _ -> Nothing
  where
    each p = case unLoc p of
      ParPat _ inner -> each inner
      ConPat _ (L _ r) args
        | Just EachCon <- loopWordOf r,
          PrefixArgs (_ : _) <- conPatArgs args ->
            Just p
      _ -> Nothing

-- | The pattern after @Each@, as written without the word: @p@ in
-- @Each p@, @C a b@ in @Each C a b@. Nothing if there are several
-- patterns and the first is not a constructor alone.
eachPattern :: LPat GhcPs -> Maybe (LPat GhcPs)
eachPattern each = case unLoc each of
  ConPat _ _ args | PrefixArgs (p : ps) <- conPatArgs args -> case (ps, unLoc p) of
    ([], _) -> Just p
    (_, ConPat _ c args')
      | PrefixArgs [] <- conPatArgs args' ->
          Just (L (noAnnSrcSpan (getLocA each)) (withConPat c ps (unLoc each)))
    _ -> Nothing
  _ -> Nothing

-- | The element of a comprehension, if it is a signature @f :: ty@ with
-- @f@ unqualified and lowercase: the name and the type.
eachSignature :: Comprehension -> Maybe (LocatedN RdrName, LHsSigWcType GhcPs)
eachSignature c = case unLoc (stripParens c.element) of
  ExprWithTySig _ (L _ (HsVar _ f@(L _ (Unqual o)))) ty@HsWC {}
    | isVarOcc o, not (isSymOcc o) -> Just (f, ty)
  _ -> Nothing
  where
    stripParens le = case unLoc le of
      HsPar _ inner -> stripParens inner
      _ -> le

-- | The unqualified names inside, by spelling, binders included.
spellingsInside :: (Data a) => a -> Set LexicalFastString
spellingsInside x =
  Set.fromList [LexicalFastString (occNameFS o) | L _ (Unqual o) <- namesIn x]

-- | The unqualified names inside, by spelling, binders included, with
-- the @let@ qualifiers of loops left out. A placeholder spelled only
-- there is used only by other name bindings.
spellingsOutsideLoopLets :: (Data a) => a -> Set LexicalFastString
spellingsOutsideLoopLets x =
  Set.fromList [LexicalFastString (occNameFS o) | Unqual o <- outsideLoopLets x]

-- | The names inside, the @let@ qualifiers of loops left out.
outsideLoopLets :: (Data a) => a -> [RdrName]
outsideLoopLets x
  | Just (L _ r) <- cast x :: Maybe (LocatedN RdrName) = [r]
  | Just le <- cast x,
    Just c <- exprEach le =
      concatMap outsideLoopLets (filter notLet c.qualifiers) ++ outsideLoopLets c.element
  | Just b <- cast x, Just ms <- eachEquation b = concatMap (match . unLoc) ms
  | Just m <- cast x, Just _ <- eachAlternative m = match m
  | noSyntaxInside x = []
  | otherwise = concat (gmapQ outsideLoopLets x)
  where
    match :: Match GhcPs (LHsExpr GhcPs) -> [RdrName]
    match m =
      concatMap outsideLoopLets (matchPats m)
        ++ concat
          [ concatMap outsideLoopLets (filter notLet gs) ++ outsideLoopLets body
          | L _ (GRHS _ gs body) <- rhsList m.m_grhss
          ]
        ++ outsideLoopLets m.m_grhss.grhssLocalBinds
    notLet s = case unLoc s of
      LetStmt {} -> False
      _ -> True

-- | Where a keyword head is reported: at its first pattern.
nameSpan :: LMatch GhcPs (LHsExpr GhcPs) -> SrcSpan
nameSpan (L l m) = case matchPats m of
  p : _ -> getLocA p
  [] -> locA l

-- | Group the clauses, check them, and swap them for stubs.
collect :: [LHsDecl GhcPs] -> Collection
collect ds =
  Collection
    { groups = gs,
      stray = [e | Block ms <- items, Bad e <- map entry ms],
      decls = rewrite gs sigs (zipWith3 Placed items (spots items) ds)
    }
  where
    items = map item ds
    sigs = signatures ds
    gs = map (group sigs) (namesInOrder (concatMap runsOf (sequencesOf items)))

-- | The good clauses of each sequence.
sequencesOf :: [Item] -> [[Clause]]
sequencesOf = go []
  where
    go acc is = case is of
      [] -> close acc
      Block ms : rest -> go (acc ++ [c | Good c <- map entry ms]) rest
      Doc _ : rest -> go acc rest
      Other : rest -> close acc ++ go [] rest
    close acc = [acc | not (null acc)]

-- | Split a sequence into runs of one name.
runsOf :: [Clause] -> [NonEmpty Clause]
runsOf = NonEmpty.groupBy (\a b -> occ a == occ b)

occ :: Clause -> OccName
occ c = rdrNameOcc (unLoc c.name)

-- | All the runs of one name, in order.
data Runs = Runs {name :: OccName, runs :: NonEmpty (NonEmpty Clause)}

-- | The runs of each name, names in the order of their first run.
namesInOrder :: [NonEmpty Clause] -> [Runs]
namesInOrder rs =
  [Runs o rs' | o <- firstSeen emptyOccSet rs, Just rs' <- [lookupOccEnv byName o]]
  where
    byName :: OccEnv (NonEmpty (NonEmpty Clause))
    byName = foldr add emptyOccEnv rs
    add r env = extendOccEnv_Acc (NonEmpty.<|) pure env (runOcc r) r
    firstSeen seen xs = case xs of
      [] -> []
      r : rest
        | runOcc r `elemOccSet` seen -> firstSeen seen rest
        | otherwise -> runOcc r : firstSeen (extendOccSet seen (runOcc r)) rest
    runOcc = occ . NonEmpty.head

-- | The position of a declaration in the module, counted from 0.
newtype DeclIndex = DeclIndex Int
  deriving (Eq)

-- | A top-level signature of one name, and where it stands.
data TopSignature = TopSignature {index :: DeclIndex, signature :: Signature}

-- | The top-level signatures, one per name they give a type.
signatures :: [LHsDecl GhcPs] -> [TopSignature]
signatures ds =
  [ TopSignature (DeclIndex i) Signature {name = n, written = t, at = locA l}
  | (i, L l (SigD _ (TypeSig _ ns t))) <- zip [0 ..] ds,
    n <- ns
  ]

-- | The first signature of a name.
signatureOf :: [TopSignature] -> OccName -> Maybe TopSignature
signatureOf sigs o =
  case [s | s <- sigs, rdrNameOcc (unLoc s.signature.name) == o] of
    s : _ -> Just s
    [] -> Nothing

-- | Build and check the group of one name.
group :: [TopSignature] -> Runs -> Group
group sigs named =
  Group
    { name = o,
      signature = sig,
      clauses = cs,
      status
    }
  where
    o = named.name
    firstRun :| laterRuns = named.runs
    cs = sconcat named.runs
    sig = (.signature) <$> signatureOf sigs o
    first = NonEmpty.head firstRun
    rdr = unLoc first.name
    apart =
      [ DiscontiguousMacroClauses
          ( MkDiscontiguousMacroClauses
              { macro = rdr,
                first = first.at,
                apart = (NonEmpty.head r).at
              }
          )
      | r <- laterRuns
      ]
    shape = if null apart then arityProblem rdr cs ++ kindProblem rdr cs else []
    others = apart ++ shape
    signed = case sig of
      Just s -> Right s
      Nothing ->
        Left (MissingMacroSignature MkMissingMacroSignature {at = first.at, macro = rdr})
    status = case (signed, allOrErrors (fmap (equation rdr) cs)) of
      (Right s, Right es) -> case others of
        [] ->
          Checked
            Definition
              { name = o,
                signature = s,
                arity = length first.patterns,
                kind = bodyKind (NonEmpty.head es).body,
                equations = es
              }
        p : ps -> Broken (p :| ps)
      (Left m, Right _) -> Broken (m :| others)
      (Right _, Left gs) -> Broken (gs `appendList` others)
      (Left m, Left gs) -> Broken (m <| gs `appendList` others)

-- | Every value, or every error if there is one.
allOrErrors :: NonEmpty (Either e a) -> Either (NonEmpty e) (NonEmpty a)
allOrErrors (x :| xs) = case nonEmpty xs of
  Nothing -> either (Left . pure) (Right . pure) x
  Just rest -> case (x, allOrErrors rest) of
    (Right a, Right as) -> Right (a <| as)
    (Left e, Left es) -> Left (e <| es)
    (Left e, Right _) -> Left (pure e)
    (Right _, Left es) -> Left es

-- | A clause as an equation, or its guards as a problem.
equation :: RdrName -> Clause -> Either Diagnostic Equation
equation rdr c = case c.rhs of
  Unguarded b ->
    Right Equation {patterns = c.patterns, body = b, binds = c.binds, at = c.at}
  Guarded -> Left (MalformedMacroBody (MkMalformedMacroBody {at = c.at, macro = rdr}))

-- | The first clause whose number of patterns differs from the first.
arityProblem :: RdrName -> NonEmpty Clause -> [Diagnostic]
arityProblem rdr (c :| cs) = case [d | d <- cs, count d /= count c] of
  d : _ ->
    [ MacroArityMismatch
        ( MkMacroArityMismatch
            { macro = rdr,
              problem = ClausesDiffer (MkClausesDiffer {first = arity c, other = arity d})
            }
        )
    ]
  [] -> []
  where
    count x = length x.patterns
    arity x = ClauseArity {at = x.at, patterns = count x}

-- | The first unguarded clause whose kind differs from the first one.
kindProblem :: RdrName -> NonEmpty Clause -> [Diagnostic]
kindProblem rdr cs = case kinds of
  k0 : rest -> case [k | k <- rest, not (sameKind k.kind k0.kind)] of
    k1 : _ -> [MixedMacroKinds (MkMixedMacroKinds {macro = rdr, first = k0, other = k1})]
    [] -> []
  [] -> []
  where
    kinds =
      [ ClauseKind {at = c.at, kind = bodyKind b}
      | c@Clause {rhs = Unguarded b} <- NonEmpty.toList cs
      ]

sameKind :: BodyKind -> BodyKind -> Bool
sameKind a b = case (a, b) of
  (ExpressionBody, ExpressionBody) -> True
  (DeclarationsBody, DeclarationsBody) -> True
  (TypeBody, TypeBody) -> True
  _ -> False

-- | A top-level declaration with what 'collect' knows about it.
data Placed = Placed {item :: Item, spot :: Spot, decl :: LHsDecl GhcPs}

-- | Drop the clause blocks and their doc comments, and add a stub
-- after the first signature of each macro that has one.
rewrite :: [Group] -> [TopSignature] -> [Placed] -> [LHsDecl GhcPs]
rewrite gs sigs xs = concat [keep x ++ stubsAfter (DeclIndex i) | (i, x) <- zip [0 ..] xs]
  where
    keep x = case x.item of
      Block _ -> []
      Doc doc | dropsDoc x.spot doc -> []
      _ -> [x.decl]
    firstSigs = [s | g <- gs, Just s <- [signatureOf sigs g.name]]
    stubsAfter i =
      [stub s.signature.name s.signature.at | s <- firstSigs, s.index == i]
