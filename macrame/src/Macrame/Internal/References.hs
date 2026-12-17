-- MonoLocalBinds: the generic walks have local functions with class
-- constraints, which need their own signatures anyway.
{-# LANGUAGE MonoLocalBinds #-}

-- | The ordinary names of macro bodies: which ones are looked up where
-- they are written, and what they become where they land. Pure.
--
-- See Note [Names resolved where they are written].
module Macrame.Internal.References
  ( -- * Candidates
    Candidate (..),
    Exclusions (..),
    exclusionsOf,
    candidates,

    -- * Tables
    References,
    noReferences,
    referencesOf,

    -- * Names a use defines
    Resolving (..),
    DefinedName (..),
    NameClass (..),
    definedBy,

    -- * Resolving a body
    ResolveEnv (..),
    ResolvedBody (..),
    AmbiguousHit (..),
    resolveBody,

    -- * Code helpers
    placeholderSpaces,
    methodBinderSpans,

    -- * Landing
    Choice (..),
    landingChoice,
    Landed (..),
    LandedAs (..),

    -- * Markers
    marker,
    markerIndex,
    markersIn,
  )
where

import Data.Char (isDigit)
import Data.Data (Data, gfoldl, gmapM, gmapQ)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Data.FastString (LexicalFastString (..), fsLit)
import GHC.Hs
  ( ClsInstDecl (..),
    DataFamInstDecl (..),
    FamEqn (..),
    GhcPs,
    HsBindLR (..),
    HsExpr (..),
    HsMatchContext,
    LHsDecl,
    Pat (..),
    Sig (..),
    TyFamInstDecl (..),
    getLHsInstDeclClass_maybe,
  )
import GHC.Parser.Annotation (LocatedN, getLocA, noAnnSrcSpan)
import GHC.Types.Name.Occurrence
  ( NameSpace,
    OccName,
    isDataOcc,
    isTcOcc,
    isTvOcc,
    isVarOcc,
    mkDataOcc,
    mkOccNameFS,
    mkRecFieldOccFS,
    mkTcOcc,
    mkVarOcc,
    occNameFS,
    occNameSpace,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), RealSrcSpan, SrcSpan (..), isSubspanOf, unLoc)
import GHC.Unit.Module (Module, mkModule, mkModuleName, stringToUnit)
import GHC.Utils.Lexeme (isLexCon)
import GHC.Utils.Monad.State.Strict (State, get, put, runState)
import Macrame.Internal.Compat (bindsList)
import Macrame.Internal.Hygiene
  ( Occurrence (..),
    Scoping (..),
    Visibility (..),
    fieldLabel,
    isFieldBind,
    isFreshName,
    punName,
    punned,
    unpun,
  )
import Macrame.Internal.Regroup (isApart)
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Macrame.Internal.Table
  ( EntitySpace (..),
    StoredEntity (..),
    StoredReference (..),
    StoredResolution (..),
    WrittenSpace (..),
    writtenName,
  )
import Macrame.Internal.Term
  ( Code,
    Hole (..),
    IdentSource,
    Identifier (..),
    Landing (..),
    Loop (..),
    Meaning (..),
    NameAnswers (..),
    Node (..),
    Piece (..),
    Qualifier (..),
    Syntax (..),
    Term (..),
    Use (..),
    noSyntaxInside,
    placeholderIndex,
    resolveCode,
    subterms,
    traverseParts,
    useWithArguments,
    withHoles,
    withMeaning,
    withSyntax,
  )

{- Note [Names resolved where they are written]

A name in a macro body means what it means in the module of the body,
not where the macro is used. So the defining module looks the names of
each body up after GHC renamed it, and stores what they refer to in its
table. At a use in another module, a name that was found becomes an
original name (module and name), which GHC finds without any import.

Which names: the candidates. Every name of a body except those that
bind (the walk's binders), those that refer to a local binder of the
body or may be bound by something hygiene can't see (a record
wildcard, a splice), those inside opaque forms, type variables, head
variables and placeholders, and fresh names. A field label is always a
candidate, with the constructor of its construction or pattern. The
variable of a pun in a construction or an update is a candidate too,
at the label's place. The method binders and signatures of an
instance are looked up like references: GHC wants the class's method.

An uppercase name is looked up both as a constructor and as a type.
Where it lands picks the answer: in a type, a name with no type answer
takes the constructor, as a promoted constructor.

At the use, the body is renamed first (hygiene), then:

- a name inside opaque code is decided at once: its place in the
  result is known;
- a name that stands alone (an Ident) carries its answers until it
  lands: in an expression, in a type, or at a binder. A binder keeps
  its name.

Left as written: a name not found, any name of the module's own
clauses (uses in the defining module see the same scope), and an
unqualified name that the outermost use itself defines at top level
(a declaration use is expanded twice to know them: see
Note [Expansion] in "Macrame.Internal.Expand").

An ambiguous name becomes a marker. When the outermost use is done, a
marker still in the result is reported as AmbiguousName. A marker
dropped on the way (an argument a clause ignores) is never reported.
-}

-- * Candidates

-- | A name of a body to look up after renaming, and where.
data Candidate = Candidate {written :: LocatedN RdrName, writtenSpace :: WrittenSpace}

-- | What leaves a name out. See
-- Note [Names resolved where they are written].
data Exclusions = Exclusions
  { -- | Where names bind: binders and top-level definitions.
    binders :: Set RealSrcSpan,
    -- | Names that refer to a local binder, or may be bound by
    -- something hygiene can't see.
    locals :: Set RealSrcSpan,
    opaque :: [SrcSpan]
  }

-- | The exclusions of a body: from its scoping and the binders.
exclusionsOf :: Scoping -> Set RealSrcSpan -> Exclusions
exclusionsOf s bs =
  Exclusions
    { binders = bs,
      locals =
        Set.fromList
          [ r
          | o <- s.occurrences,
            isJust o.binder || o.visibility == PossiblyBound,
            RealSrcSpan r _ <- [getLocA o.written]
          ],
      opaque = s.opaqueForms
    }

-- | The candidates of a body. See
-- Note [Names resolved where they are written].
candidates :: Exclusions -> Term -> [Candidate]
candidates ex t =
  [Candidate s.written sp | s <- spotsIn t, included ex s, sp <- s.spaces]

-- | Every spot of a term, in its parts, metadata and holes.
spotsIn :: Term -> [Spot]
spotsIn t = concatMap (concatMap spotsIn . (.fields)) t.metadata ++ inNode t.node
  where
    inNode n = case n of
      Ident i -> identSpots i
      Code c -> codeSpots c ++ concatMap (spotsIn . (.term)) c.holes
      Use u -> concatMap spotsIn u.arguments
      Loop l -> concatMap spotsIn (loopTerms l)
      _ -> concatMap spotsIn (subterms n)

-- | The spot of an identifier, unless it is a macro name or a type named
-- after descOf.
identSpots :: Identifier -> [Spot]
identSpots i = case i.referent of
  Just _ -> []
  Nothing
    | lookable i.name ->
        [Spot (L (noAnnSrcSpan i.at) i.name) (spellingSpaces i.name) PlainSpot]
    | otherwise -> []

-- | The spots of code.
codeSpots :: Code -> [Spot]
codeSpots c = snd (runState (withSyntax collect c.syntax) [])
  where
    collect :: (Data a) => a -> State [Spot] ()
    collect x = () <$ walkSpots (\sp -> Nothing <$ modifyS (sp :)) x
    modifyS f = get >>= put . f

-- | The terms of a loop: generator lists and the repeated term.
loopTerms :: Loop -> [Term]
loopTerms l = [xs | Generator _ xs <- l.qualifiers] ++ [l.repeated]

-- Spots

-- | A name in code, where to look it up, and what kind of name it is.
data Spot = Spot
  { written :: LocatedN RdrName,
    -- | Where to look, in order.
    spaces :: [WrittenSpace],
    kind :: SpotKind
  }

-- | What a name in code is.
data SpotKind
  = -- | Any name.
    PlainSpot
  | -- | A field label: never a local name.
    LabelSpot
  | -- | A binder of an instance: a method, its signature, an associated
    -- type.
    MemberSpot
  | -- | The variable of a pun in a construction or an update.
    PunSpot

-- | Whether a spot is a candidate. See
-- Note [Names resolved where they are written].
included :: Exclusions -> Spot -> Bool
included ex s = case getLocA s.written of
  RealSrcSpan r _ ->
    not (inOpaque r) && case s.kind of
      PlainSpot -> not (Set.member r ex.binders) && not (Set.member r ex.locals)
      PunSpot -> not (Set.member r ex.locals)
      LabelSpot -> True
      MemberSpot -> True
  UnhelpfulSpan _ -> False
  where
    inOpaque r = any (\o -> RealSrcSpan r mempty `isSubspanOf` o) ex.opaque

-- | Whether a name can be looked up: written unqualified or qualified,
-- not a type variable, a placeholder, a fresh name or a marker.
lookable :: RdrName -> Bool
lookable r = case r of
  Unqual o -> plain o
  Qual _ o -> plain o
  _ -> False
  where
    plain o =
      not (isTvOcc o)
        && placeholderIndex r == Nothing
        && markerIndex r == Nothing
        && not (isFreshName r)

-- | Where a name written alone is looked up, by its spelling.
spellingSpaces :: RdrName -> [WrittenSpace]
spellingSpaces r
  | conLike r = [WrittenConstructor, WrittenType]
  | otherwise = [WrittenValue]

-- | Whether a name is spelled like a constructor or a type.
conLike :: RdrName -> Bool
conLike = isLexCon . occNameFS . rdrNameOcc

-- | Where a name of code is looked up, by its name space.
nameSpaces :: RdrName -> [WrittenSpace]
nameSpaces r
  | isVarOcc o = [WrittenValue]
  | isDataOcc o = [WrittenConstructor]
  | isTcOcc o, conLike r = [WrittenType, WrittenConstructor]
  | isTcOcc o = [WrittenType]
  | otherwise = []
  where
    o = rdrNameOcc r

-- | A record form, for the fields inside it.
data RecordForm = RecordForm
  { -- | The constructor as written. Nothing in an update.
    constructor :: Maybe String,
    -- | Whether a pun uses a variable: in a construction or an update.
    punUses :: Bool
  }

-- | Visit every spot of some syntax: the function gives a new name, or
-- Nothing to keep it. A pun whose label or variable changes is written
-- out, @label = variable@, so the variable keeps its own name.
walkSpots ::
  forall m a. (Monad m, Data a) => (Spot -> m (Maybe RdrName)) -> a -> m a
walkSpots f = go Nothing Map.empty
  where
    go :: forall b. (Data b) => Maybe RecordForm -> Members -> b -> m b
    go rf ms x
      -- The function's name in a match is the binding's again: GHC's
      -- renamer ignores it and uses the binding's.
      | Just Refl <- eqT @b @(HsMatchContext (LocatedN RdrName)) = pure x
      | Just Refl <- eqT @b @(ClsInstDecl GhcPs) =
          gmapM (go Nothing (ms <> memberBinders x)) x
      | Just Refl <- eqT @b @(HsExpr GhcPs) = case x of
          RecordCon {rcon_con = c} -> gmapM (go (record (Just c) True) ms) x
          RecordUpd {} -> gmapM (go (record Nothing True) ms) x
          _ -> gmapM (go Nothing ms) x
      | Just Refl <- eqT @b @(Pat GhcPs) = case x of
          ConPat {pat_con = c} -> gmapM (go (record (Just c) False) ms) x
          _ -> gmapM (go Nothing ms) x
      | isFieldBind x, Just r <- rf = field r ms x
      | Just Refl <- eqT @b @(LocatedN RdrName) = name ms x
      | noSyntaxInside x = pure x
      | otherwise = gmapM (go rf ms) x
    record c uses =
      Just RecordForm {constructor = writtenName . unLoc <$> c, punUses = uses}
    name :: Members -> LocatedN RdrName -> m (LocatedN RdrName)
    name ms n@(L l r)
      | lookable r,
        sp@(_ : _) <- nameSpaces r = do
          new <- f $ case member of
            Just cls -> Spot n [WrittenMember cls] MemberSpot
            Nothing -> Spot n sp PlainSpot
          pure (maybe n (L l) new)
      | otherwise = pure n
      where
        member = case getLocA n of
          RealSrcSpan s _ -> Map.lookup s ms
          UnhelpfulSpan _ -> Nothing
    -- A field: its label, then its variable if it is a pun, else its
    -- right side.
    field :: forall b. (Data b) => RecordForm -> Members -> b -> m b
    field r ms x = do
      x' <- gmapMi (\i d -> if i == 1 then label r d else pure d) x
      case fieldLabel x of
        Just lb | punned x -> do
          new <-
            if r.punUses
              then f (Spot (punName lb) [WrittenValue] PunSpot)
              else pure Nothing
          let relabelled = fmap unLoc (fieldLabel x') /= Just (unLoc lb)
          pure $ case new of
            Just v -> unpun (L (getLocN lb) v) x'
            Nothing
              | relabelled -> unpun (punName lb) x'
              | otherwise -> x'
        _ -> gmapMi (\i d -> if i == 2 then go Nothing ms d else pure d) x'
    label :: forall b. (Data b) => RecordForm -> b -> m b
    label r d
      | Just Refl <- eqT @b @(LocatedN RdrName) = case d of
          L l lr
            | lookable lr -> do
                new <- f (Spot d [WrittenField r.constructor] LabelSpot)
                pure (maybe d (L l) new)
          _ -> pure d
      | noSyntaxInside d = pure d
      | otherwise = gmapM (label r) d
    getLocN (L l _) = l

-- | The binders of the instances around: their spans, each with the
-- class of its instance as written, if it can be looked up.
type Members = Map RealSrcSpan (Maybe String)

-- | The binders of an instance: methods, signatures, associated types.
memberBinders :: ClsInstDecl GhcPs -> Members
memberBinders d = case d of
  ClsInstDecl {cid_poly_ty = ty, cid_tyfam_insts = tfs, cid_datafam_insts = dfs} ->
    Map.fromSet (const cls) (methodBinders d <> Set.fromList (types ++ datas))
    where
      cls = case unLoc <$> getLHsInstDeclClass_maybe ty of
        Just r | lookable r -> Just (writtenName r)
        _ -> Nothing
      types =
        [r | L _ TyFamInstDecl {tfid_eqn = e} <- tfs, r <- realSpan e.feqn_tycon]
      datas =
        [r | L _ DataFamInstDecl {dfid_eqn = e} <- dfs, r <- realSpan e.feqn_tycon]
      realSpan n = [r | RealSrcSpan r _ <- [getLocA n]]

-- | The spans of the method binders and signatures of an instance.
methodBinders :: ClsInstDecl GhcPs -> Set RealSrcSpan
methodBinders d = case d of
  ClsInstDecl {cid_binds = bs, cid_sigs = ss} ->
    Set.fromList $
      [ r
      | b <- bindsList bs,
        not (isApart b),
        FunBind {fun_id = n} <- [unLoc b],
        RealSrcSpan r _ <- [getLocA n]
      ]
        ++ [ r
           | s <- ss,
             n <- sigNames (unLoc s),
             RealSrcSpan r _ <- [getLocA n]
           ]
  where
    -- An instance signature is a ClassOpSig to the parser.
    sigNames s = case s of
      TypeSig _ ns _ -> ns
      ClassOpSig _ _ ns _ -> ns
      _ -> []

-- | The name space of each placeholder of code, by number.
placeholderSpaces :: Code -> Map Int NameSpace
placeholderSpaces c = Map.fromList (withSyntax found c.syntax)
  where
    found :: (Data a) => a -> [(Int, NameSpace)]
    found x = case cast x of
      Just (r :: RdrName) ->
        [(n, occNameSpace (rdrNameOcc r)) | Just n <- [placeholderIndex r]]
      Nothing
        | noSyntaxInside x -> []
        | otherwise -> concat (gmapQ found x)

-- | The spans of the method binders and signatures of the instances in
-- code.
methodBinderSpans :: Code -> Set RealSrcSpan
methodBinderSpans c = case c.syntax of
  DeclsSyntax ds -> found ds
  _ -> Set.empty
  where
    found :: (Data a) => a -> Set RealSrcSpan
    found x = case cast x of
      Just (d :: ClsInstDecl GhcPs) -> methodBinders d
      Nothing
        | noSyntaxInside x -> Set.empty
        | otherwise -> Set.unions (gmapQ found x)

-- | 'gmapM' with the place of each child, from 0.
gmapMi ::
  forall m a. (Monad m, Data a) => (forall d. (Data d) => Int -> d -> m d) -> a -> m a
gmapMi f x = fst <$> run (gfoldl k z x) 0
  where
    k :: forall d b. (Data d) => Indexed m (d -> b) -> d -> Indexed m b
    k (Indexed g) d = Indexed $ \i -> do
      (h, j) <- g i
      d' <- f j d
      pure (h d', j + 1)
    z :: forall g. g -> Indexed m g
    z c = Indexed (\i -> pure (c, i))
    run (Indexed g) = g

newtype Indexed m c = Indexed (Int -> m (c, Int))

-- * Tables

-- | What the names of one clause were where it was written, by
-- spelling and name space.
type References = Map (String, WrittenSpace) Resolution

-- | No references: names stay as written.
noReferences :: References
noReferences = Map.empty

-- | The references a table stored for a clause.
referencesOf :: [StoredReference] -> References
referencesOf rs =
  Map.fromList [((r.written, r.writtenSpace), resolution r.resolution) | r <- rs]
  where
    resolution m = case m of
      Refers e -> Found (entityOf e)
      AmbiguousAmong a (b :| bs) -> Ambiguous (entityOf a) (entityOf b :| map entityOf bs)

-- | The entity of a stored one, in its name space.
entityOf :: StoredEntity -> Entity
entityOf e =
  Entity
    { home = mkModule (stringToUnit e.unit) (mkModuleName e.home),
      occ = case e.entitySpace of
        ValueSpace -> mkVarOcc e.occ
        FieldSpace parent -> mkRecFieldOccFS (fsLit parent) (fsLit e.occ)
        ConstructorSpace -> mkDataOcc e.occ
        TypeSpace -> mkTcOcc e.occ
    }

-- * Names a use defines

-- | Whether names are resolved, and the names that the outermost use
-- defines at top level, which stay as written. See Note [Expansion]
-- in "Macrame.Internal.Expand".
data Resolving = NotResolving | Resolving (Set DefinedName)

-- | A name defined at top level, by its spelling and kind.
data DefinedName = DefinedName {spelling :: LexicalFastString, nameClass :: NameClass}
  deriving (Eq, Ord, Show)

-- | The kinds of names that can clash: values and fields share one.
data NameClass = ValueOrField | Constructor | Type
  deriving (Eq, Ord, Show)

-- | The names some declarations define at top level.
definedBy :: ([LHsDecl GhcPs] -> [OccName]) -> [LHsDecl GhcPs] -> Set DefinedName
definedBy defined ds =
  Set.fromList [DefinedName (spellingOf o) (classOf o) | o <- defined ds]
  where
    classOf o
      | isDataOcc o = Constructor
      | isTcOcc o = Type
      | otherwise = ValueOrField

-- | Whether a name stays as written because the use defines it.
definedHere :: Resolving -> RdrName -> NameClass -> Bool
definedHere r n c = case (r, n) of
  (Resolving ds, Unqual o) -> Set.member (DefinedName (spellingOf o) c) ds
  _ -> False

spellingOf :: OccName -> LexicalFastString
spellingOf = LexicalFastString . occNameFS

-- | The kind of a name looked up in a name space. A member is a value
-- or a type, by its own name space.
spaceClass :: RdrName -> WrittenSpace -> NameClass
spaceClass r s = case s of
  WrittenValue -> ValueOrField
  WrittenField _ -> ValueOrField
  WrittenConstructor -> Constructor
  WrittenType -> Type
  WrittenMember _
    | isTcOcc (rdrNameOcc r) -> Type
    | otherwise -> ValueOrField

-- * Resolving a body

-- | A name in code that was ambiguous where it was written: the number
-- of its marker, and its candidates.
data AmbiguousHit = AmbiguousHit
  { index :: Int,
    name :: RdrName,
    writtenAt :: SrcSpan,
    among :: NonEmpty Entity
  }

-- | What resolving a body needs.
data ResolveEnv = ResolveEnv
  { exclusions :: Exclusions,
    references :: References,
    resolving :: Resolving,
    -- | The clause's text, to quote a name.
    clauseText :: Maybe String
  }

-- | A body resolved: the body, its ambiguous names, and the number of
-- the next marker.
data ResolvedBody = ResolvedBody
  { term :: Term,
    hits :: [AmbiguousHit],
    nextMarker :: Int
  }

-- | What a body's names were where it was written: names in code are
-- decided, each identifier gets its answers. Markers are numbered from
-- the one given. See Note [Names resolved where they are written].
resolveBody :: ResolveEnv -> Int -> Term -> ResolvedBody
resolveBody env n0 t0 =
  let (t, (hs, n)) = runState (term t0) ([], n0)
   in ResolvedBody {term = t, hits = reverse hs, nextMarker = n}
  where
    ex = env.exclusions
    refs = env.references
    term :: Term -> State ([AmbiguousHit], Int) Term
    term t = do
      ms <- traverse piece t.metadata
      node <- case t.node of
        Ident i -> pure (Ident (answered i))
        Code c -> do
          c' <- resolveCode (walkSpots spot) c
          hs <- traverse (\h -> Hole h.site <$> term h.term) c.holes
          pure (Code (withHoles hs c'))
        Use u -> (\as -> Use (useWithArguments as u)) <$> traverse term u.arguments
        Loop l -> Loop <$> loop l
        n -> traverseParts term n
      pure t {metadata = ms, node}
    piece p = Piece p.tag <$> traverse term p.fields
    loop l = do
      qs <- traverse qualifier l.qualifiers
      r <- term l.repeated
      pure MkLoop {at = l.at, qualifiers = qs, repeated = r}
    qualifier q = case q of
      Generator p xs -> Generator p <$> term xs
      LetBindings _ -> pure q
    -- An identifier gets both answers, if it is a candidate with one.
    answered i = case identSpots i of
      [s]
        | included ex s,
          NotLookedUp <- i.meaning,
          found (asValue i) || found (asType i) ->
            withMeaning
              ( LookedUp
                  NameAnswers
                    { asValue = asValue i,
                      asType = asType i,
                      writtenAt = i.at,
                      clauseText = env.clauseText
                    }
              )
              i
      _ -> i
    asValue i = look i.name (if conLike i.name then WrittenConstructor else WrittenValue)
    asType i
      | conLike i.name = look i.name WrittenType
      | otherwise = NotInScope
    look r s = Map.findWithDefault NotInScope (writtenName r, s) refs
    found r = case r of
      NotInScope -> False
      _ -> True
    spot :: Spot -> State ([AmbiguousHit], Int) (Maybe RdrName)
    spot s
      | included ex s = choose s.spaces
      | otherwise = pure Nothing
      where
        r = unLoc s.written
        choose sps = case sps of
          [] -> pure Nothing
          sp : rest
            | definedHere env.resolving r (spaceClass r sp) -> pure Nothing
            | otherwise -> case look r sp of
                Found e -> pure (Just (Orig e.home e.occ))
                Ambiguous a bs -> do
                  (hits, n) <- get
                  let h =
                        AmbiguousHit
                          { index = n,
                            name = r,
                            writtenAt = getLocA s.written,
                            among = a :| toList bs
                          }
                  put (h : hits, n + 1)
                  pure (Just (marker n (occNameSpace (rdrNameOcc r))))
                NotInScope -> choose rest

-- * Landing

-- | What an identifier becomes where it lands.
data Choice
  = -- | This name, and what it is.
    Emit RdrName LandedAs
  | -- | A marker: the name was ambiguous there, among these.
    Mark (NonEmpty Entity)

-- | What a landed name is.
data LandedAs = ResolvedTo Entity | LeftAsWritten | Marked

-- | An identifier that landed. Only tests read these now; the check
-- for names captured in the defining module will need them.
data Landed = Landed
  { from :: IdentSource,
    writtenIn :: Module,
    name :: RdrName,
    landing :: Landing,
    landedAt :: SrcSpan,
    outcome :: LandedAs
  }

-- | What an identifier becomes where it lands. See
-- Note [Names resolved where they are written].
landingChoice :: Resolving -> Landing -> Identifier -> Choice
landingChoice resolving l i = case i.meaning of
  Decided r -> Emit r LeftAsWritten
  NotLookedUp -> asWritten
  LookedUp a -> case l of
    BinderLanding -> asWritten
    ValueLanding
      | conLike i.name -> pick [(Constructor, a.asValue)]
      | otherwise -> pick [(ValueOrField, a.asValue)]
    TypeLanding
      | conLike i.name -> pick [(Type, a.asType), (Constructor, a.asValue)]
      | otherwise -> asWritten
  where
    asWritten = Emit i.name LeftAsWritten
    pick cs = case cs of
      [] -> asWritten
      (c, r) : rest
        | definedHere resolving i.name c -> asWritten
        | otherwise -> case r of
            Found e -> Emit (Orig e.home e.occ) (ResolvedTo e)
            Ambiguous a bs -> Mark (a :| toList bs)
            NotInScope -> pick rest

-- * Markers

-- | The name that stands for an ambiguous name, number n.
marker :: Int -> NameSpace -> RdrName
marker n ns = Unqual (mkOccNameFS ns (fsLit (markerPrefix ++ show n)))

-- | The number of a marker. Nothing for any other name.
markerIndex :: RdrName -> Maybe Int
markerIndex r = case r of
  Unqual o -> case splitAt (length markerPrefix) (occNameString o) of
    (p, ds@(_ : _)) | p == markerPrefix, all isDigit ds -> Just (read ds)
    _ -> Nothing
  _ -> Nothing

markerPrefix :: String
markerPrefix = "Ambiguous%"

-- | The markers in a term, in order: in its identifiers, code and
-- holes. Not in metadata: it is never written.
markersIn :: Term -> [Int]
markersIn t = inNode t.node
  where
    inNode n = case n of
      Ident i -> case i.meaning of
        Decided r -> maybe [] pure (markerIndex r)
        _ -> []
      Code c -> withSyntax names c.syntax ++ concatMap (markersIn . (.term)) c.holes
      Use u -> concatMap markersIn u.arguments
      Loop l -> concatMap markersIn (loopTerms l)
      _ -> concatMap markersIn (subterms n)
    names :: (Data a) => a -> [Int]
    names x = case cast x of
      Just (r :: RdrName) -> maybe [] pure (markerIndex r)
      Nothing
        | noSyntaxInside x -> []
        | otherwise -> concat (gmapQ names x)
