-- | One pass over a parsed module, which lists the names, uses of
-- @expand@ and quotations it meets, each with where it was met.
--
-- See Note [The walk] and Note [Name roles].
module Macrame.Internal.Walk
  ( -- * Events
    Event (..),
    What (..),
    NameRole (..),

    -- * Context
    Context (..),
    Owner (..),
    Use (..),
    Region (..),
    Within (..),

    -- * Uses of expand
    ExprUse (..),
    TypeUse (..),
    exprUse,
    typeUse,
    lineUse,
    declQuotations,
    stripPar,

    -- * Spreads
    SpreadOf (..),
    exprSpread,
    typeSpread,
    patSpread,
    bareWord,

    -- * Walking
    walk,
    clauseEvents,
  )
where

import Data.Data (Data, gmapQ)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy (Proxy (..))
import Data.Typeable (TyCon, cast, typeOf, typeRep, typeRepTyCon)
import GHC.Data.FastString (FastString)
import GHC.Hs
  ( ConDecl,
    ExprLStmt,
    FamilyDecl,
    FieldOcc,
    ForeignDecl (..),
    FunDep,
    GRHS (..),
    GRHSs (..),
    GhcPs,
    HsBindLR (..),
    HsDecl (..),
    HsExpr (..),
    HsFieldBind,
    HsLocalBindsLR (..),
    HsModule (..),
    HsQuote (..),
    HsTyPat,
    HsType (..),
    HsUntypedSplice (..),
    HsValBindsLR (..),
    ImportDecl (..),
    ImportDeclQualifiedStyle (..),
    ImportListInterpretation (..),
    InjectivityAnn,
    LHsDecl,
    LHsExpr,
    LHsType,
    LMatch,
    LPat,
    Match (..),
    Pat (..),
    PatSynBind (..),
    PromotionFlag (..),
    RecordPatSynField,
    RuleBndr,
    Sig (..),
    SpliceDecl (..),
    SpliceDecoration (..),
    StmtLR (..),
    TyClDecl,
  )
import GHC.Parser.Annotation (LocatedN, getLocA, locA)
import GHC.Types.Name.Occurrence (OccName, isSymOcc, isTvOcc, isVarOcc, occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
import Macrame.Internal.Clause
  ( Body (..),
    Comprehension (..),
    clauseBlock,
    clauseHead,
    eachAlternative,
    eachEquation,
    eachSignature,
    exprEach,
    keywordOf,
    wholeBodyQuotation,
  )
import Macrame.Internal.Compat
  ( ConArgs (..),
    bindsList,
    conPatArgs,
    matchPats,
    quasiQuoter,
    rhsList,
  )
import Macrame.Internal.Diagnostic (Keyword (..), SpreadForm (..))
import Macrame.Internal.Term (noSyntaxInside)

{- Note [The walk]

walk goes over a parsed module once and lists events: a name in some
role, a use of expand, a misplaced expand, a quotation. Each event
carries its context: who owns it (the clauses of a macro, an outermost
use, or the module), the region (ordinary code, or the head, body or
where part of a clause), and whether it is inside an argument of
expand.

Passes that only report or filter use the event list. Passes that
rewrite code use exprUse and typeUse, and the same rules for owners and
regions, on the syntax tree itself.

It is a hand-written Data traversal: handlers for the nodes that
matter, gmapQ for the rest. Each handler takes the names it reports
and doesn't walk into them again, so each name written in the source
gives at most one event.

Owners: the clauses of a macro own everything in them, uses included.
Outside clauses, an outermost use owns itself (its own event, so its
macro name too) and its arguments, nested uses included. A clause with
no usable name is owned by the module, uses in it included: only a use
in ordinary code is an outermost use.

Clauses: the walk skips 'macro' and the first pattern (the name),
whatever it is. Other patterns are in the head region, the where part in
the where region. A body that is exactly a [d| ... |] or [t| ... |] is
walked inside, with no event for the quotation itself; any other
unguarded body is walked as it is. Guards and guarded bodies count as
the where region, so they get no quotation errors: the clause already
has an error for its guards.

Quotations: a name quotation ('f, ''T) gives no event and is not
walked into. The others give an event and are walked into.

Every expression and type is walked, wherever it stands: patterns,
pragmas, splices, quotations. A quasi-quote's text is not: the parser
keeps it as a string.

Quasi-quotes: the quoter [q| ... |] is an occurrence. Before 9.14 GHC
keeps no location for it, so Compat works it out.

Type patterns (f @a x, g (type a)): their type variables bind.

Record puns: in the parsed tree the right side of a pun is a
placeholder that GHC fills in when it renames. So for a pun the walk
takes the field name and gives it the role of the right side: a binder
in a pattern, an occurrence in an expression.
-}

{- Note [Name roles]

Defines: names a declaration at the top, or right inside a class or
instance: function and pattern bindings, signatures, foreign imports,
the fields of a data constructor, and the fields of a record pattern
synonym. Also the names of type-level declarations, wherever they are:
data, newtype, type synonym, type and data family, class, data
constructors (H98 and GADT) and pattern synonyms. The family of an
instance, and the names in standalone kind signatures and pattern
synonym signatures, are not: they are OtherOccurrence.

Binds: local variables: patterns, local functions and signatures,
the other arguments of a pattern synonym, variables of a RULES or
SPECIALISE pragma, type variables of a type pattern (@a, type a), and
type variable binders. Type variable binders are the type
variables that no other handler takes, so the walk never looks at the
binder types, which change between GHC versions.

ImportsByName: a name in the import list of an import that is not
qualified. A hiding list and the list of a qualified import give no
event.

Exports: a name in the export list.

LoopBinds: in a clause body, the variables of a loop's generator
patterns and the placeholders of its lets. An uppercase loop variable
is a constructor pattern: no event. The function of an equation loop
and the name of a signature loop are Defines or Binds, as if written
without the loop. The words each and Each give no event.

ExprOccurrence, TypeOccurrence, OtherOccurrence: everything else, like
field names in construction, patterns and updates, fixity declarations,
pragmas, and the names of a functional dependency.
-}

-- | Something the walk met, and where.
data Event = Event {context :: Context, what :: What}

-- | What the walk met.
data What
  = NameEvent NameRole (LocatedN RdrName)
  | ExprUseEvent ExprUse
  | TypeUseEvent TypeUse
  | -- | An unqualified @expand@ that is not the head of a use.
    MalformedExpandEvent SrcSpan
  | -- | A quotation, other than a name quotation.
    QuotationEvent SrcSpan

-- | What a name does where it is written. Each constructor is
-- described in Note [Name roles].
data NameRole
  = -- | Declares a top-level name, or a class or instance member.
    Defines
  | -- | Binds a local name.
    Binds
  | -- | Binds a loop variable or a placeholder of a loop's @let@.
    LoopBinds
  | -- | In the import list of an import that is not qualified.
    ImportsByName
  | -- | In the export list.
    Exports
  | ExprOccurrence
  | TypeOccurrence
  | -- | Any other occurrence: field names, fixities, pragmas.
    OtherOccurrence

-- | Where an event happened. See Note [The walk].
data Context = Context {owner :: Owner, region :: Region, within :: Within}

-- | What an event belongs to.
data Owner
  = -- | The clauses of this macro.
    InClausesOf OccName
  | -- | An outermost use outside clauses.
    InUse Use
  | -- | Nothing more precise: the rest of the module.
    InModule

-- | A use of a macro.
data Use = Use {macro :: LocatedN RdrName, at :: SrcSpan}

-- | The part of the module an event is in.
data Region = OrdinaryCode | ClauseHead | ClauseBody | ClauseWhere

-- | Whether an event is inside an argument of @expand@.
data Within = Free | InExpandArgument

-- | @expand m a1 ... an@ in an expression.
data ExprUse = ExprUse
  { -- | The word @expand@.
    expand :: SrcSpan,
    macro :: LocatedN RdrName,
    arguments :: [LHsExpr GhcPs],
    -- | The whole use.
    at :: SrcSpan
  }

-- | @expand m a1 ... an@ in a type.
data TypeUse = TypeUse
  { -- | The word @expand@.
    expand :: SrcSpan,
    macro :: LocatedN RdrName,
    arguments :: [LHsType GhcPs],
    -- | The whole use.
    at :: SrcSpan
  }

-- | A use of @expand@ in an expression: the unqualified @expand@
-- applied to a bare name, then to the arguments. Parentheses and type
-- applications end the chain of applications.
exprUse :: LHsExpr GhcPs -> Maybe ExprUse
exprUse whole = spine whole []
  where
    spine (L l e) args = case e of
      HsApp _ f a -> spine f (a : args)
      HsVar _ (L _ h) | isExpand h -> case args of
        L _ (HsVar _ n@(L _ r)) : rest
          | isBareName r ->
              Just
                ExprUse {expand = locA l, macro = n, arguments = rest, at = getLocA whole}
        _ -> Nothing
      _ -> Nothing

-- | A use of @expand@ in a type, as 'exprUse'. Kind applications end
-- the chain too.
typeUse :: LHsType GhcPs -> Maybe TypeUse
typeUse whole = spine whole []
  where
    spine (L l t) args = case t of
      HsAppTy _ f a -> spine f (a : args)
      HsTyVar _ _ (L _ h) | isExpand h -> case args of
        L _ (HsTyVar _ NotPromoted n@(L _ r)) : rest
          | isBareName r ->
              Just
                TypeUse {expand = locA l, macro = n, arguments = rest, at = getLocA whole}
        _ -> Nothing
      _ -> Nothing

-- | A declaration that is a naked line and a use: at the top level, or
-- in a quotation of declarations. A line in @$(..)@ is not one.
lineUse :: LHsDecl GhcPs -> Maybe ExprUse
lineUse d = case unLoc d of
  SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice) ->
    exprUse (stripPar e)
  _ -> Nothing

-- | The spans of the [d| |] quotations in some syntax, nested ones
-- included.
declQuotations :: (Data a) => a -> [SrcSpan]
declQuotations x = case cast x of
  Just (L l (HsUntypedBracket _ (DecBrL _ ds)) :: LHsExpr GhcPs) ->
    locA l : declQuotations ds
  _
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ declQuotations x)

-- | Drop parentheses around an expression.
stripPar :: LHsExpr GhcPs -> LHsExpr GhcPs
stripPar le = case unLoc le of
  HsPar _ inner -> stripPar inner
  _ -> le

-- | A spread form: which word, and the operand.
data SpreadOf a = SpreadOf {form :: SpreadForm, operand :: a}

-- | @spread x@ or @Spread x@ in an expression: an application whose
-- function is the bare word, unqualified and with no parentheses.
exprSpread :: LHsExpr GhcPs -> Maybe (SpreadOf (LHsExpr GhcPs))
exprSpread le = case unLoc le of
  HsApp _ (L _ (HsVar _ (L _ r))) a -> (\f -> SpreadOf f a) <$> spreadWord r
  _ -> Nothing

-- | @spread t@ or @Spread t@ in a type, as 'exprSpread'. The word is not
-- promoted.
typeSpread :: LHsType GhcPs -> Maybe (SpreadOf (LHsType GhcPs))
typeSpread lt = case unLoc lt of
  HsAppTy _ (L _ (HsTyVar _ NotPromoted (L _ r))) a ->
    (\f -> SpreadOf f a) <$> spreadWord r
  _ -> Nothing

-- | The operand of @Spread p@ in a pattern: the bare word applied to
-- one pattern.
patSpread :: LPat GhcPs -> Maybe (LPat GhcPs)
patSpread lp = case unLoc lp of
  ConPat _ (L _ r) args
    | Just UpperSpread <- spreadWord r,
      PrefixArgs [p] <- conPatArgs args ->
        Just p
  _ -> Nothing

-- | The operand of a @Spread@ in a pattern as a bare word: an
-- unqualified name that is not an operator, maybe in parentheses.
bareWord :: LPat GhcPs -> Maybe (LocatedN RdrName)
bareWord lp = case unLoc lp of
  ParPat _ p -> bareWord p
  VarPat _ n -> plain n
  ConPat _ n args | PrefixArgs [] <- conPatArgs args -> plain n
  _ -> Nothing
  where
    plain n = case unLoc n of
      Unqual o | not (isSymOcc o) -> Just n
      _ -> Nothing

-- | Which spread word a name is, unqualified.
spreadWord :: RdrName -> Maybe SpreadForm
spreadWord r = case r of
  Unqual o -> case occNameString o of
    "spread" -> Just LowerSpread
    "Spread" -> Just UpperSpread
    _ -> Nothing
  _ -> Nothing

isExpand :: RdrName -> Bool
isExpand r = case keywordOf r of
  Just ExpandWord -> True
  _ -> False

-- | A name that can follow @expand@: not an operator, qualified or not.
isBareName :: RdrName -> Bool
isBareName r = case r of
  Unqual o -> not (isSymOcc o)
  Qual _ o -> not (isSymOcc o)
  _ -> False

-- Walking

-- | Where binders are: at the top (or right inside a class or
-- instance), or inside something.
data Depth = Top | Local

-- | What the walk carries down.
data Env = Env
  { -- | The context of events met here.
    current :: Context,
    depth :: Depth,
    -- | The role of pattern variables.
    binder :: NameRole,
    -- | The role of the names of record fields.
    field :: NameRole,
    -- | Pattern variables already reported as pattern synonym
    -- arguments.
    skip :: [OccName],
    -- | Inside a type pattern, where type variables bind.
    typePattern :: Bool
  }

topEnv :: Env
topEnv =
  Env
    { current = Context {owner = InModule, region = OrdinaryCode, within = Free},
      depth = Top,
      binder = Binds,
      field = OtherOccurrence,
      skip = [],
      typePattern = False
    }

-- | List the events of a module. See Note [The walk].
walk :: HsModule GhcPs -> [Event]
walk m =
  concatMap imported m.hsmodImports
    ++ maybe [] (map (event topEnv . NameEvent Exports) . names) m.hsmodExports
    ++ concatMap decl m.hsmodDecls
  where
    imported (L _ i) = case i of
      ImportDecl {ideclQualified = NotQualified, ideclImportList = Just (Exactly, l)} ->
        map (event topEnv . NameEvent ImportsByName) (names l)
      _ -> []
    decl d = case clauseBlock d of
      Just ms -> concatMap clause ms
      Nothing -> go topEnv d

-- | The events of one macro clause, as 'walk' lists them.
clauseEvents :: LMatch GhcPs (LHsExpr GhcPs) -> [Event]
clauseEvents = clause

-- | The events of one macro clause. See Note [The walk].
clause :: LMatch GhcPs (LHsExpr GhcPs) -> [Event]
clause lm@(L _ m) =
  concatMap (go (inRegion ClauseHead)) (drop 1 (matchPats m))
    ++ go (inRegion ClauseWhere) m.m_grhss.grhssLocalBinds
    ++ case rhsList m.m_grhss of
      [L _ (GRHS _ [] e)] -> case wholeBodyQuotation e of
        Just (DeclsBody _ ds) -> go (inRegion ClauseBody) {depth = Top} ds
        Just (TyBody _ t) -> go (inRegion ClauseBody) t
        Just (ExprBody b) -> go (inRegion ClauseBody) b
        Nothing -> go (inRegion ClauseBody) e
      gs -> go (inRegion ClauseWhere) gs
  where
    owner = either (const InModule) (InClausesOf . rdrNameOcc . unLoc) (clauseHead lm)
    inRegion r =
      topEnv {current = Context {owner, region = r, within = Free}, depth = Local}

event :: Env -> What -> Event
event env = Event env.current

-- | The walk itself: a handler for each node that matters, gmapQ for
-- the rest.
go :: (Data a) => Env -> a -> [Event]
go env x
  | Just (_ :: SrcSpan) <- cast x = []
  | Just (_ :: FastString) <- cast x = []
  | Just (_ :: String) <- cast x = []
  | Just (_ :: RdrName) <- cast x = []
  | Just e <- cast x = expr env e
  | Just t <- cast x = ty env t
  | Just (d :: HsDecl GhcPs) <- cast x, inBody env, Just evs <- signatureLoop env d = evs
  | Just p <- cast x = pat env p
  | Just b <- cast x = bind env b
  | Just s <- cast x = sig env s
  | Just mt <- cast x = match env mt
  | Just (d :: TyClDecl GhcPs) <- cast x = declaring env d
  | Just (d :: FamilyDecl GhcPs) <- cast x = declaring env d
  | Just (c :: ConDecl GhcPs) <- cast x = declaring env {field = Defines} c
  | Just (f :: FieldOcc GhcPs) <- cast x =
      map (event env . NameEvent env.field) (take 1 (names f))
  | Just (r :: RuleBndr GhcPs) <- cast x = ruleBinder env r
  | Just (t :: HsTyPat GhcPs) <- cast x = children env {typePattern = True} t
  | Just (q :: HsUntypedSplice GhcPs) <- cast x = splice env q
  | Just (f :: FunDep GhcPs) <- cast x =
      map (event env . NameEvent TypeOccurrence) (names f)
  | Just (i :: InjectivityAnn GhcPs) <- cast x =
      map (event env . NameEvent TypeOccurrence) (names i)
  | Just f <- cast x = foreignDecl env f
  | Just n <- cast x = [event env (NameEvent (leftover n) n)]
  | typeRepTyCon (typeOf x) == fieldBindTyCon = fieldBind env x
  | otherwise = children env x

children :: (Data a) => Env -> a -> [Event]
children env = concat . gmapQ (go env)

-- | A type-level declaration or a constructor: the names right under
-- it are what it declares.
declaring :: (Data a) => Env -> a -> [Event]
declaring env = concat . gmapQ child
  where
    child :: (Data d) => d -> [Event]
    child c
      | Just (n :: LocatedN RdrName) <- cast c = [event env (NameEvent Defines n)]
      | Just (ns :: NonEmpty (LocatedN RdrName)) <- cast c =
          map (event env . NameEvent Defines) (NonEmpty.toList ns)
      | otherwise = go env c

-- | A name no handler took: a type variable binder, or some other
-- occurrence. See Note [Name roles].
leftover :: LocatedN RdrName -> NameRole
leftover (L _ r)
  | isTvOcc (rdrNameOcc r) = Binds
  | otherwise = OtherOccurrence

-- | Every name in a piece of syntax.
names :: (Data a) => a -> [LocatedN RdrName]
names x = case cast x of
  Just n -> [n]
  Nothing -> concat (gmapQ names x)

expr :: Env -> LHsExpr GhcPs -> [Event]
expr env0 le@(L l e)
  | Just u <- exprUse le =
      event (ownedBy u.macro u.at env) (ExprUseEvent u)
        : concatMap (go (inUse u.macro u.at env)) u.arguments
  | inBody env0, Just c <- exprEach le = comprehension env c
  | otherwise = case e of
      HsVar _ n@(L nl r)
        | isExpand r -> [event env (MalformedExpandEvent (locA nl))]
        | otherwise -> [event env (NameEvent ExprOccurrence n)]
      HsUntypedBracket _ q -> case q of
        VarBr {} -> []
        DecBrL _ ds -> quotation : go env {depth = Top} ds
        _ -> quotation : go env q
      HsTypedBracket _ b -> quotation : go env b
      _ -> children env e
  where
    env = env0 {depth = Local, binder = Binds}
    quotation = event env (QuotationEvent (locA l))

ty :: Env -> LHsType GhcPs -> [Event]
ty env lt@(L _ t)
  | Just u <- typeUse lt =
      event (ownedBy u.macro u.at env) (TypeUseEvent u)
        : concatMap (go (inUse u.macro u.at env)) u.arguments
  | otherwise = case t of
      HsTyVar _ _ n -> [occurrence n]
      HsOpTy _ _ a op b -> occurrence op : go env a ++ go env b
      _ -> children env t
  where
    occurrence n@(L nl r)
      | env.typePattern && isTvOcc (rdrNameOcc r) = event env (NameEvent Binds n)
      | isExpand r = event env (MalformedExpandEvent (locA nl))
      | otherwise = event env (NameEvent TypeOccurrence n)

-- | Inside the arguments of a use.
inUse :: LocatedN RdrName -> SrcSpan -> Env -> Env
inUse n at env =
  owned {current = owned.current {within = InExpandArgument}}
  where
    owned = ownedBy n at env

-- | At a use: an outermost use in ordinary code owns what is under it.
-- In a clause, the owner stays (see Note [The walk]).
ownedBy :: LocatedN RdrName -> SrcSpan -> Env -> Env
ownedBy n at env = env {current = env.current {owner}}
  where
    owner = case (env.current.owner, env.current.region) of
      (InModule, OrdinaryCode) -> InUse Use {macro = n, at}
      (o, _) -> o

-- | In a pattern, a variable name right under a pattern node is a
-- binder: a variable, an as-pattern or an n+k pattern.
pat :: Env -> LPat GhcPs -> [Event]
pat env (L _ p) = concat (gmapQ child p)
  where
    child :: (Data d) => d -> [Event]
    child c = case cast c of
      Just n@(L _ r)
        | not (isVarOcc (rdrNameOcc r)) -> []
        | rdrNameOcc r `elem` env.skip -> []
        | otherwise -> [event env (NameEvent env.binder n)]
      Nothing -> go env c

bind :: Env -> HsBindLR GhcPs GhcPs -> [Event]
bind env b = case b of
  _ | inBody env, Just ms <- eachEquation b -> concatMap (equationLoop env . unLoc) ms
  FunBind {fun_id = n, fun_matches = mg} -> event env (NameEvent here n) : go local mg
  PatBind {pat_lhs = lhs, pat_rhs = rhs} -> go local {binder = here} lhs ++ go local rhs
  PatSynBind _ psb -> patSyn local psb
  _ -> children env b
  where
    here = defining env
    local = env {depth = Local, binder = Binds}

defining :: Env -> NameRole
defining env = case env.depth of
  Top -> Defines
  Local -> Binds

-- | The name of a pattern synonym defines; its arguments bind, and the
-- same variables in the pattern are not reported again.
patSyn :: Env -> PatSynBind GhcPs GhcPs -> [Event]
patSyn env psb = case psb of
  PSB {psb_id = name, psb_args = args, psb_def = def, psb_dir = dir} ->
    let ns = arguments args
     in event env (NameEvent Defines name)
          : [event env (NameEvent role n) | (role, n) <- ns]
          ++ go env {skip = map (rdrNameOcc . unLoc . snd) ns} def
          ++ go env dir
  where
    -- A record field defines a selector; other arguments are local.
    arguments :: (Data a) => a -> [(NameRole, LocatedN RdrName)]
    arguments x
      | Just (f :: RecordPatSynField GhcPs) <- cast x = map (Defines,) (fieldNames f)
      | Just n <- cast x = [(Binds, n)]
      | otherwise = concat (gmapQ arguments x)
    fieldNames :: (Data a) => a -> [LocatedN RdrName]
    fieldNames x = case cast x of
      Just (f :: FieldOcc GhcPs) -> take 1 (names f)
      Nothing -> concat (gmapQ fieldNames x)

sig :: Env -> Sig GhcPs -> [Event]
sig env s = case s of
  TypeSig _ ns t -> map (event env . NameEvent (defining env)) ns ++ go env t
  ClassOpSig _ _ ns t -> map (event env . NameEvent Defines) ns ++ go env t
  _ -> children env s

-- | The name of the function is in the match context too: skip it.
match :: Env -> Match GhcPs (LHsExpr GhcPs) -> [Event]
match env m
  | inBody env,
    Just _ <- eachAlternative m =
      concatMap (go env) (matchPats m) ++ loopRhs env m
  | otherwise = concatMap (go env) (matchPats m) ++ go env m.m_grhss

-- Loops

-- | Whether the walk is in the body of a clause: only there loops count.
inBody :: Env -> Bool
inBody env = case env.current.region of
  ClauseBody -> True
  _ -> False

-- | A comprehension loop: its qualifiers and its element.
comprehension :: Env -> Comprehension -> [Event]
comprehension env c = concatMap (qualifier env) c.qualifiers ++ go env c.element

-- | One equation of a binding of each: the first pattern is the name of
-- the function.
equationLoop :: Env -> Match GhcPs (LHsExpr GhcPs) -> [Event]
equationLoop env m = case matchPats m of
  L _ (VarPat _ f) : ps ->
    event env (NameEvent (defining env) f) : concatMap (go local) ps ++ loopRhs local m
  ps -> concatMap (go local) ps ++ loopRhs local m
  where
    local = env {depth = Local, binder = Binds}

-- | The right sides of an equation or alternative loop: the guards are
-- its qualifiers.
loopRhs :: Env -> Match GhcPs (LHsExpr GhcPs) -> [Event]
loopRhs env m =
  concat
    [ concatMap (qualifier env) gs ++ go env body
    | L _ (GRHS _ gs body) <- rhsList m.m_grhss
    ]
    ++ go env m.m_grhss.grhssLocalBinds

-- | A line of declarations that is a signature loop.
signatureLoop :: Env -> HsDecl GhcPs -> Maybe [Event]
signatureLoop env d = case d of
  SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice)
    | Just c <- exprEach (stripPar e),
      Just (f, sigTy) <- eachSignature c ->
        Just
          ( event env (NameEvent (defining env) f)
              : go env sigTy
              ++ concatMap (qualifier env) c.qualifiers
          )
  _ -> Nothing

-- | A qualifier of a loop: the variables of a generator pattern and the
-- placeholders of a let bind in the loop.
qualifier :: Env -> ExprLStmt GhcPs -> [Event]
qualifier env q = case unLoc q of
  BindStmt _ p xs -> go env {binder = LoopBinds} p ++ go env xs
  LetStmt _ (HsValBinds _ (ValBinds _ bs sigs)) ->
    concatMap (letBinding . unLoc) (bindsList bs) ++ go env sigs
  _ -> go env q
  where
    letBinding b = case b of
      FunBind {fun_id = n, fun_matches = mg} ->
        event env (NameEvent LoopBinds n) : go env mg
      PatBind {pat_lhs = p, pat_rhs = r} -> go env {binder = LoopBinds} p ++ go env r
      _ -> go env b

-- | A quasi-quoter is an occurrence. See Note [The walk].
splice :: Env -> HsUntypedSplice GhcPs -> [Event]
splice env q = case quasiQuoter q of
  Just n -> [event env (NameEvent OtherOccurrence n)]
  Nothing -> children env q

ruleBinder :: Env -> RuleBndr GhcPs -> [Event]
ruleBinder env = concat . gmapQ child
  where
    child :: (Data d) => d -> [Event]
    child c = case cast c of
      Just n -> [event env (NameEvent Binds n)]
      Nothing -> go env c

foreignDecl :: Env -> ForeignDecl GhcPs -> [Event]
foreignDecl env f = case f of
  ForeignImport {fd_name = n, fd_sig_ty = t} -> event env (NameEvent Defines n) : go env t
  _ -> children env f

fieldBindTyCon :: TyCon
fieldBindTyCon = typeRepTyCon (typeRep (Proxy @HsFieldBind))

-- | A field of a record construction, pattern or update. Found by its
-- type constructor, since the type of its left side differs between
-- updates and the rest, and between GHC versions.
fieldBind :: (Data a) => Env -> a -> [Event]
fieldBind env x
  | or [b | Pun b <- parts],
    label : _ <- concat [ns | Label ns <- parts],
    Just r <- rhs =
      case r of
        PatRhs -> [event env (NameEvent env.binder label) | notSkipped label]
        _ -> [punExpr label]
  | otherwise = children env x
  where
    parts = gmapQ part x
    part :: (Data d) => d -> Part
    part c
      | Just b <- cast c = Pun b
      | Just (_ :: LPat GhcPs) <- cast c = PatRhs
      | Just (_ :: LHsExpr GhcPs) <- cast c = ExprRhs
      | otherwise = Label (names c)
    rhs = case [p | p <- parts, isRhs p] of
      p : _ -> Just p
      [] -> Nothing
    isRhs p = case p of
      PatRhs -> True
      ExprRhs -> True
      _ -> False
    notSkipped (L _ r) = rdrNameOcc r `notElem` env.skip
    punExpr n@(L nl r)
      | isExpand r = event env (MalformedExpandEvent (locA nl))
      | otherwise = event env (NameEvent ExprOccurrence n)

-- | A child of a record field. 'fieldBind' sorts the children with
-- gmapQ, which needs one result type for all of them: hence a 'Bool'
-- for the pun flag rather than a match on the field.
data Part = Pun Bool | PatRhs | ExprRhs | Label [LocatedN RdrName]
