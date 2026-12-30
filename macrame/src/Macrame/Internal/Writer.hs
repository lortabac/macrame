{-# LANGUAGE MonoLocalBinds #-}

-- | Writing terms back as GHC syntax. Metadata is dropped: that is
-- erasure.
--
-- 'Nothing' means a term this syntax can't hold, or a placeholder that
-- can't be filled. Maybe, not Either: callers must never pass such a
-- term, so any Nothing is a bug and needs no reason. See Note [Terms]
-- in "Macrame.Internal.Term".
module Macrame.Internal.Writer
  ( -- * Writing
    writeExpr,
    writeType,
    writeDecls,
    asOneExpr,
    asOneType,

    -- * Spreads
    spliceElements,
  )
where

import Data.Data (Data, gmapM, gmapQ)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, listToMaybe)
import Data.Type.Equality ((:~:) (..))
import Data.Typeable (cast, eqT)
import GHC.Builtin.Types (consDataConName, listTyConName, unitDataCon)
import GHC.Core.DataCon (dataConName)
import GHC.Data.FastString (FastString)
import GHC.Hs
  ( ConDecl (..),
    DataDefnCons (..),
    DerivClauseTys (..),
    GhcPs,
    HsArg (..),
    HsBindLR (..),
    HsConDeclGADTDetails,
    HsConDeclH98Details,
    HsDecl (..),
    HsExpr (..),
    HsLit (..),
    HsSigType (..),
    HsTupArg (..),
    HsTupleSort (..),
    HsTyLit (..),
    HsType (..),
    HsUntypedSplice (..),
    LConDecl,
    LHsBinds,
    LHsContext,
    LHsDecl,
    LHsExpr,
    LHsSigType,
    LHsType,
    LHsTypeArg,
    LMatch,
    LPat,
    Pat (..),
    PromotionFlag (..),
    SpliceDecl (..),
    SpliceDecoration (..),
    SrcSpanAnnA,
    mkHsImplicitSigType,
    mkHsWildCardBndrs,
  )
import GHC.Hs.Expr (noSyntaxExpr)
import GHC.Hs.Type (mkHsOpTy)
import GHC.Hs.Utils (mkHsFractional, mkHsIntegral, mkHsOpApp, mkHsPar)
import GHC.Parser.Annotation (LocatedN, getLocA, noAnn, noAnnSrcSpan)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name.Occurrence
  ( OccName,
    isDataOcc,
    isFieldOcc,
    isVarOcc,
    mkDataOccFS,
    mkTcOccFS,
    mkTyVarOccFS,
    mkVarOccFS,
    occNameFS,
    occNameString,
  )
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SourceText (IntegralLit (..), SourceText (..))
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, getLoc, unLoc)
import GHC.Utils.Lexeme (isLexCon, isLexVarId)
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Compat
  ( FieldForm (..),
    PrefixField,
    RecordFieldDecl,
    bindsFromList,
    bindsList,
    fieldForm,
    gadtRecordFields,
    h98PrefixFields,
    h98RecordFields,
    matchPats,
    newRecordField,
    prefixConFrom,
    prefixFields,
    prefixPatArgs,
    recordConFrom,
    recordFieldForm,
    recordFieldLabels,
    withFieldType,
    withRecordField,
  )
import Macrame.Internal.Description (isPosCon, isRecCon)
import Macrame.Internal.Regroup (Origin (..), Sourced (..), regroupBinds, regroupDecls)
import Macrame.Internal.Term
  ( Code,
    Elements (..),
    Hole (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
    Meaning (..),
    Node (..),
    Sign (..),
    SiteKind (..),
    Syntax (..),
    Term (..),
    atomicExpr,
    atomicType,
    noSyntaxInside,
    placeholderIndex,
  )

-- | A term as an expression.
writeExpr :: Term -> Maybe (LHsExpr GhcPs)
writeExpr t = case t.node of
  Ident i -> Just (located (HsVar noExtField (name i.at (exprName (emitted i)))))
  Lit l -> Just (exprLiteral t.at l)
  List xs -> located . ExplicitList noAnn <$> traverse writeExpr xs
  Tuple a b cs ->
    (\es -> located (ExplicitTuple noAnn (map (Present noExtField) es) Boxed))
      <$> traverse writeExpr (a : b : cs)
  Unit -> Just (located (HsVar noExtField (name t.at (Exact (dataConName unitDataCon)))))
  Annotated e ty ->
    (\x y -> mkHsPar (located (ExprWithTySig noAnn x (sigType y))))
      <$> writeExpr e
      <*> writeType ty
  App f xs ->
    foldl (\g x -> located (HsApp noExtField g x))
      <$> asOneExpr f
      <*> traverse asOneExpr (NonEmpty.toList xs)
  TypeForm x -> located . HsEmbTy noAnn . mkHsWildCardBndrs <$> asOneType x
  Use _ -> Nothing
  Bound _ -> Nothing
  ConsChain xs tl ->
    foldr (\e rest -> located (mkHsOpApp e cons rest))
      <$> asOneExpr tl
      <*> traverse asOneExpr (NonEmpty.toList xs)
  Node _ _ -> Nothing
  Spreading _ -> Nothing
  Unchecked _ -> Nothing
  Loop _ -> Nothing
  Code c -> case c.syntax of
    ExprSyntax e -> filled c e
    TySyntax _ -> Nothing
    DeclsSyntax _ -> Nothing
    AltSyntax _ -> Nothing
  where
    located = L (noAnnSrcSpan t.at)
    cons = Exact consDataConName
    sigType ty =
      mkHsWildCardBndrs (L (noAnnSrcSpan (getLocA ty)) (mkHsImplicitSigType ty))

-- | A term as a type.
writeType :: Term -> Maybe (LHsType GhcPs)
writeType t = case t.node of
  Ident i -> Just (located (HsTyVar noAnn NotPromoted (name i.at (typeName (emitted i)))))
  Lit l -> located . HsTyLit noExtField <$> typeLiteral l
  List xs -> case xs of
    [] -> Just (located (HsTyVar noAnn NotPromoted (name t.at (Exact listTyConName))))
    [x] -> located . HsListTy noAnn <$> writeType x
    _ -> located . HsExplicitListTy noAnn NotPromoted <$> traverse writeType xs
  Tuple a b cs -> tuple <$> traverse writeType (a : b : cs)
  Unit -> Just (tuple [])
  Annotated x k ->
    (\a b -> located (HsParTy noAnn (located (HsKindSig noAnn a b))))
      <$> writeType x
      <*> writeType k
  App f xs ->
    foldl (\g x -> located (HsAppTy noExtField g x))
      <$> asOneType f
      <*> traverse asOneType (NonEmpty.toList xs)
  TypeForm x -> writeType x
  Use _ -> Nothing
  Bound _ -> Nothing
  ConsChain xs tl ->
    foldr (\x rest -> located (mkHsOpTy NotPromoted x cons rest))
      <$> asOneType tl
      <*> traverse asOneType (NonEmpty.toList xs)
  Node _ _ -> Nothing
  Spreading _ -> Nothing
  Unchecked _ -> Nothing
  Loop _ -> Nothing
  Code c -> case c.syntax of
    TySyntax ty -> filled c ty
    ExprSyntax _ -> Nothing
    DeclsSyntax _ -> Nothing
    AltSyntax _ -> Nothing
  where
    cons = name t.at (Exact consDataConName)
    located :: a -> GenLocated SrcSpanAnnA a
    located = L (noAnnSrcSpan t.at)
    tuple = located . HsTupleTy noAnn HsBoxedOrConstraintTuple

-- | A term as declarations: opaque declaration code, filled. A line of
-- it that was a use is replaced by the declarations of its hole, and
-- the equations are joined again: see Note [Regrouping equations] in
-- "Macrame.Internal.Regroup".
writeDecls :: Term -> Maybe [LHsDecl GhcPs]
writeDecls t = case t.node of
  Code c | DeclsSyntax ds <- c.syntax -> filled c ds
  _ -> Nothing

-- | A term as a case alternative: the code of an alternative loop,
-- filled.
writeAlt :: Term -> Maybe (LMatch GhcPs (LHsExpr GhcPs))
writeAlt t = case t.node of
  Code c | AltSyntax m <- c.syntax -> filled c m
  _ -> Nothing

-- | 'writeExpr', in parentheses unless it is an atom.
asOneExpr :: Term -> Maybe (LHsExpr GhcPs)
asOneExpr t = parenthesise <$> writeExpr t
  where
    parenthesise e
      | atomicExpr (unLoc e) = e
      | otherwise = mkHsPar e

-- | 'writeType', in parentheses unless it is an atom.
asOneType :: Term -> Maybe (LHsType GhcPs)
asOneType t = parenthesise <$> writeType t
  where
    parenthesise ty@(L l x)
      | atomicType x = ty
      | otherwise = L l (HsParTy noAnn ty)

name :: SrcSpan -> RdrName -> LocatedN RdrName
name at = L (noAnnSrcSpan at)

exprLiteral :: SrcSpan -> Literal -> LHsExpr GhcPs
exprLiteral at l = case l.value of
  IntegerLit sign i ->
    signed sign . HsOverLit noExtField . mkHsIntegral $
      IL {il_text = source, il_neg = False, il_value = i}
  FractionalLit sign f -> signed sign (HsOverLit noExtField (mkHsFractional f))
  -- The renamer overloads it under OverloadedStrings, as it does for a
  -- string from the parser.
  StringLit s -> located (HsLit noExtField (HsString source s))
  CharLit c -> located (HsLit noExtField (HsChar source c))
  where
    located = L (noAnnSrcSpan at)
    source = SourceText l.written
    signed sign e = case sign of
      Positive -> located e
      Negative -> located (NegApp noAnn (located e) noSyntaxExpr)

typeLiteral :: Literal -> Maybe (HsTyLit GhcPs)
typeLiteral l = case l.value of
  IntegerLit Positive i -> Just (HsNumTy source i)
  IntegerLit Negative _ -> Nothing
  StringLit s -> Just (HsStrTy source s)
  CharLit c -> Just (HsCharTy source c)
  FractionalLit _ _ -> Nothing
  where
    source = SourceText l.written

-- | The name to write for an identifier: the one decided where it
-- landed, else the name as written.
emitted :: Identifier -> RdrName
emitted i = case i.meaning of
  Decided r -> r
  _ -> i.name

-- | A name for an expression: a constructor or a variable, by its
-- spelling.
exprName :: RdrName -> RdrName
exprName = respell $ \fs -> if isLexCon fs then mkDataOccFS fs else mkVarOccFS fs

-- | A name for a type: a type variable or a type constructor, by its
-- spelling.
typeName :: RdrName -> RdrName
typeName = respell $ \fs -> if isLexVarId fs then mkTyVarOccFS fs else mkTcOccFS fs

respell :: (FastString -> OccName) -> RdrName -> RdrName
respell f r = case r of
  Unqual o -> Unqual (f (occNameFS o))
  Qual m o -> Qual m (f (occNameFS o))
  _ -> r

-- Placeholders

-- | Opaque code with its placeholders filled. See Note [Terms] in
-- "Macrame.Internal.Term".
filled :: (Data a) => Code -> a -> Maybe a
filled c x = do
  y <- fill c.holes x
  if hasPlaceholder y then Nothing else Just y

-- | Fill each placeholder by where it stands: an expression, a type, or
-- a name. A spread's placeholder gives the elements, or in a constructor
-- pattern one variable per fresh name, and a loop's the copies.
fill :: forall a. (Data a) => [Hole] -> a -> Maybe a
fill hs x
  -- A whole list, so a line can become several declarations. All of it
  -- is a macro's output, so all of it counts as generated.
  | Just Refl <- eqT @a @[LHsDecl GhcPs] =
      regroupDecls . map (Sourced Generated) . concat <$> traverse decl x
  | Just Refl <- eqT @a @(LHsBinds GhcPs) =
      bindsFromList . regroupBinds . concat <$> traverse bind (bindsList x)
  | Just Refl <- eqT @a @[LMatch GhcPs (LHsExpr GhcPs)] = concat <$> traverse alt x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = case unLoc x of
      HsVar _ (L _ r) | Just n <- placeholderIndex r -> asOneExpr =<< hole n
      _ | Just r <- spliceExpr hs x -> r
      _ -> gmapM (fill hs) x
  | Just Refl <- eqT @a @(LHsType GhcPs) = case unLoc x of
      HsTyVar _ _ (L _ r) | Just n <- placeholderIndex r -> asOneType =<< hole n
      _ | Just r <- spliceType hs x -> r
      _ -> gmapM (fill hs) x
  | Just r <- spliceElements hs x = r
  -- A pattern variable takes a name (the name case below puts it in)
  -- or a string. Any other term gives Nothing.
  | Just Refl <- eqT @a @(LPat GhcPs) = case unLoc x of
      VarPat _ (L _ r) | Just n <- placeholderIndex r -> do
        t <- hole n
        case t.node of
          Ident _ -> gmapM (fill hs) x
          Lit l | StringLit s <- l.value -> Just (L (noAnnSrcSpan t.at) (stringPat l s))
          _ -> Nothing
      -- First the spreads, then the parts as usual.
      ConPat ext c args
        | Just spliced <- prefixPatArgs (fmap concat . traverse patPart) args ->
            spliced >>= \args' -> gmapM (fill hs) (L (getLoc x) (ConPat ext c args'))
      _ -> gmapM (fill hs) x
  -- The name keeps the argument's location.
  | Just Refl <- eqT @a @(LocatedN RdrName) = case x of
      L _ r | Just n <- placeholderIndex r -> do
        t <- hole n
        case t.node of
          Ident i -> Just (L (noAnnSrcSpan i.at) (inPlaceOf r (emitted i)))
          _ -> Nothing
      _ -> Just x
  | noSyntaxInside x = Just x
  | otherwise = gmapM (fill hs) x
  where
    -- An argument of a constructor pattern: a spread gives one variable
    -- per name.
    patPart :: LPat GhcPs -> Maybe [LPat GhcPs]
    patPart p = case unLoc p of
      VarPat _ (L _ r)
        | Just sp <- spreadOf hs r,
          PatternElements <- sp.elements ->
            traverse variable =<< listed sp
      _ -> Just [p]
    variable t = case t.node of
      Ident i ->
        Just . L (noAnnSrcSpan i.at) . VarPat noExtField $
          name i.at (exprName (emitted i))
      _ -> Nothing
    -- A spread's or a loop's placeholder can't stand for one term.
    hole n = case listToMaybe (drop n hs) of
      Just h | SpreadSite _ <- h.site -> Nothing
      Just h | LoopSite _ <- h.site -> Nothing
      h -> (.term) <$> h
    decl d = case lineHole d of
      Just h | LoopSite _ <- h.site -> concat <$> (traverse writeDecls =<< copies h)
      Just h -> writeDecls h.term
      Nothing -> pure <$> fill hs d
    lineHole d = case unLoc d of
      SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice)
        | HsVar _ (L _ r) <- unLoc e,
          Just n <- placeholderIndex r,
          h : _ <- drop n hs,
          lineSite h.site ->
            Just h
      _ -> Nothing
    lineSite k = case k of
      LineSite -> True
      LoopSite _ -> True
      _ -> False
    -- The placeholder of a loop in bindings: a binding of its name.
    bind b = case unLoc b of
      FunBind {fun_id = L _ r}
        | Just h <- loopHole r ->
            traverse valBind . concat =<< traverse writeDecls =<< copies h
      _ -> pure <$> fill hs b
    valBind d = case d of
      L l (ValD _ b) -> Just (L l b)
      _ -> Nothing
    -- The placeholder of a loop in alternatives: an alternative whose
    -- pattern is its name.
    alt m = case matchPats (unLoc m) of
      [L _ (VarPat _ (L _ r))] | Just h <- loopHole r -> traverse writeAlt =<< copies h
      _ -> pure <$> fill hs m
    loopHole r = do
      n <- placeholderIndex r
      h <- listToMaybe (drop n hs)
      case h.site of
        LoopSite _ -> Just h
        _ -> Nothing
    -- Expansion makes a loop's term the list of its copies.
    copies h = case h.term.node of
      List ts -> Just ts
      _ -> Nothing

-- Spreads

-- | A part of a container: one, or the elements of a spread.
data Part a = One a | Many [Term]

-- | The hole of a spread's placeholder: what its elements are, and the
-- list.
data SpreadHole = SpreadHole {elements :: Elements, list :: Term}

-- | The hole of a spread, if the name is its placeholder.
spreadOf :: [Hole] -> RdrName -> Maybe SpreadHole
spreadOf hs r = do
  n <- placeholderIndex r
  h <- listToMaybe (drop n hs)
  case h.site of
    SpreadSite e -> Just SpreadHole {elements = e, list = h.term}
    _ -> Nothing

-- | The elements of a spread. Expansion makes the term a list.
listed :: SpreadHole -> Maybe [Term]
listed s = case s.list.node of
  List ts -> Just ts
  _ -> Nothing

-- | An expression as a part: a spread, or one filled expression.
exprPart :: [Hole] -> LHsExpr GhcPs -> Maybe (Part (LHsExpr GhcPs))
exprPart hs e = case unLoc e of
  HsVar _ (L _ r) | Just s <- spreadOf hs r -> Many <$> listed s
  _ -> One <$> fill hs e

-- | A type as a part: a spread, or one filled type.
typePart :: [Hole] -> LHsType GhcPs -> Maybe (Part (LHsType GhcPs))
typePart hs t = case typeSpreadOf hs t of
  Just s -> Many <$> listed s
  Nothing -> One <$> fill hs t

-- | The hole of a spread, if the type is its placeholder.
typeSpreadOf :: [Hole] -> LHsType GhcPs -> Maybe SpreadHole
typeSpreadOf hs t = case unLoc t of
  HsTyVar _ _ (L _ r) -> spreadOf hs r
  _ -> Nothing

-- | Whether some part is a spread.
anySpread :: [Part a] -> Bool
anySpread = any $ \p -> case p of
  Many _ -> True
  One _ -> False

-- | The parts, each written: a spread's elements with the writer given.
written :: (Term -> Maybe a) -> [Part a] -> Maybe [a]
written w ps = concat <$> traverse one ps
  where
    one p = case p of
      One a -> Just [a]
      Many ts -> traverse w ts

-- | The containers of expressions that take spreads: an application, a
-- list, a boxed tuple. Nothing for other expressions.
spliceExpr :: [Hole] -> LHsExpr GhcPs -> Maybe (Maybe (LHsExpr GhcPs))
spliceExpr hs le@(L l e) = case e of
  HsApp x f a -> Just $ do
    f' <- fill hs f
    as <- written asOneExpr . pure =<< exprPart hs a
    pure (foldl (\g y -> L l (HsApp x g y)) f' as)
  ExplicitList x xs ->
    Just (L l . ExplicitList x <$> (written writeExpr =<< traverse (exprPart hs) xs))
  ExplicitTuple _ args Boxed
    | Just es <- traverse present args -> do
        ps <- traverse (exprPart hs) es
        if anySpread ps then Just (tuple <$> written writeExpr ps) else Nothing
  _ -> Nothing
  where
    present a = case a of
      Present _ y -> Just y
      _ -> Nothing
    -- One part left is that part; none is the unit.
    tuple es = case es of
      [] -> L l (HsVar noExtField (name (getLocA le) (Exact (dataConName unitDataCon))))
      [one]
        | atomicExpr (unLoc one) -> one
        | otherwise -> mkHsPar one
      _ -> L l (ExplicitTuple noAnn (map (Present noExtField) es) Boxed)

-- | The containers of types that take spreads: an application, a list,
-- ticked or not, a boxed tuple. Nothing for other types.
spliceType :: [Hole] -> LHsType GhcPs -> Maybe (Maybe (LHsType GhcPs))
spliceType hs lt@(L l t) = case t of
  HsAppTy x f a -> Just $ do
    f' <- fill hs f
    as <- written asOneType . pure =<< typePart hs a
    pure (foldl (\g y -> L l (HsAppTy x g y)) f' as)
  HsListTy _ a -> spliced [a] list
  HsExplicitListTy _ NotPromoted xs -> spliced xs list
  HsExplicitListTy x IsPromoted xs -> spliced xs (L l . HsExplicitListTy x IsPromoted)
  HsTupleTy _ HsBoxedOrConstraintTuple xs -> spliced xs tuple
  _ -> Nothing
  where
    spliced xs k = do
      ps <- traverse (typePart hs) xs
      if anySpread ps then Just (k <$> written writeType ps) else Nothing
    -- Without the tick, as many elements as there are: see 'writeType'.
    list ts = case ts of
      [] -> L l (HsTyVar noAnn NotPromoted (name (getLocA lt) (Exact listTyConName)))
      [one] -> L l (HsListTy noAnn one)
      _ -> L l (HsExplicitListTy noAnn NotPromoted ts)
    tuple ts = case ts of
      [one@(L _ y)]
        | atomicType y -> one
        | otherwise -> L l (HsParTy noAnn one)
      _ -> L l (HsTupleTy noAnn HsBoxedOrConstraintTuple ts)

-- | Put the elements of spreads in the containers of declarations that
-- take them: a context, a deriving list, the constructors of a data
-- declaration, positional and record fields, the arguments of a family
-- instance head. Nothing for anything else. The copies carry no doc.
spliceElements :: forall a. (Data a) => [Hole] -> a -> Maybe (Maybe a)
spliceElements hs x
  | Just Refl <- eqT @a @(LHsContext GhcPs) = case x of
      L l ts -> Just (L l <$> (written writeType =<< traverse (typePart hs) ts))
  | Just Refl <- eqT @a @(DerivClauseTys GhcPs) = case x of
      DctMulti y sigs -> Just (DctMulti y . concat <$> traverse derived sigs)
      _ -> Nothing
  | Just Refl <- eqT @a @(DataDefnCons (LConDecl GhcPs)) = case x of
      DataTypeCons b cs -> Just (DataTypeCons b . concat <$> traverse constructors cs)
      _ -> Nothing
  | Just Refl <- eqT @a @(HsConDeclH98Details GhcPs) =
      case h98PrefixFields (fmap concat . traverse positional) x of
        Just r -> Just r
        Nothing -> h98RecordFields (fmap concat . traverse record) x
  | Just Refl <- eqT @a @(HsConDeclGADTDetails GhcPs) =
      gadtRecordFields (fmap concat . traverse record) x
  | Just Refl <- eqT @a @[LHsTypeArg GhcPs] = Just (concat <$> traverse familyArg x)
  | otherwise = Nothing
  where
    derived :: LHsSigType GhcPs -> Maybe [LHsSigType GhcPs]
    derived s = case s of
      L l (HsSig _ _ b)
        | Just sp <- typeSpreadOf hs b,
          TypeElements <- sp.elements ->
            traverse (fmap (L l . mkHsImplicitSigType) . writeType) =<< listed sp
      _ -> pure <$> fill hs s
    constructors :: LConDecl GhcPs -> Maybe [LConDecl GhcPs]
    constructors c = case spreadField hs c of
      Just sc -> traverse (constructor c sc.field) =<< listed sc.spread
      Nothing -> pure <$> fill hs c
    positional :: PrefixField -> Maybe [PrefixField]
    positional f = case fieldForm f of
      PlainField t
        | Just sp <- typeSpreadOf hs t,
          TypeElements <- sp.elements ->
            traverse (fmap (`withFieldType` f) . asOneType) =<< listed sp
      _ -> pure <$> fill hs f
    record :: RecordFieldDecl -> Maybe [RecordFieldDecl]
    record f = case (recordFieldLabels f, recordFieldForm f) of
      ([L _ label@(Unqual o)], PlainField t)
        | occNameString o == "spread",
          Just sp <- typeSpreadOf hs t,
          FieldElements <- sp.elements ->
            traverse (recordField label f) =<< listed sp
      _ -> pure <$> fill hs f
    recordField label f term = case term.node of
      Annotated l ty
        | Ident i <- l.node ->
            (\ty' -> withRecordField (name i.at (inPlaceOf label (emitted i))) ty' f)
              <$> writeType ty
      _ -> Nothing
    familyArg :: LHsTypeArg GhcPs -> Maybe [LHsTypeArg GhcPs]
    familyArg a = case a of
      HsValArg y t
        | Just sp <- typeSpreadOf hs t,
          TypeElements <- sp.elements ->
            traverse (fmap (HsValArg y) . asOneType) =<< listed sp
      _ -> pure <$> fill hs a

-- | @Spread xs@: its field, and the spread of constructors.
data SpreadCon = SpreadCon {field :: PrefixField, spread :: SpreadHole}

-- | The constructor @Spread xs@, whose field is a placeholder. A
-- constructor with another name is not one, even with a spread field.
spreadField :: [Hole] -> LConDecl GhcPs -> Maybe SpreadCon
spreadField hs (L _ c) = case c of
  ConDeclH98 {con_name = L _ (Unqual o), con_args = args}
    | occNameString o == "Spread",
      Just [f] <- prefixFields args,
      PlainField t <- fieldForm f,
      Just sp <- typeSpreadOf hs t,
      ConstructorElements <- sp.elements ->
        Just SpreadCon {field = f, spread = sp}
  _ -> Nothing

-- | A constructor from a @Constr@ term: @PosCon C tys@ or @RecCon C
-- fields@, made from the declaration of @Spread@. Its field is the
-- template of each new field.
constructor :: LConDecl GhcPs -> PrefixField -> Term -> Maybe (LConDecl GhcPs)
constructor (L l c) field t = case t.node of
  Node tg [n, fs]
    | Ident i <- n.node,
      List xs <- fs.node,
      isPosCon tg ->
        (\ts -> L l (prefixConFrom (conName i) (map (`withFieldType` field) ts) c))
          <$> traverse asOneType xs
    | Ident i <- n.node,
      List xs <- fs.node,
      isRecCon tg ->
        (\rs -> L l (recordConFrom (conName i) rs c)) <$> traverse recordField xs
  _ -> Nothing
  where
    conName i = name i.at (exprName (emitted i))
    recordField f = case f.node of
      Annotated lb ty
        | Ident i <- lb.node ->
            newRecordField field (name i.at (exprName (emitted i))) <$> writeType ty
      _ -> Nothing

-- | A string as a pattern.
stringPat :: Literal -> FastString -> Pat GhcPs
stringPat l s = LitPat noExtField (HsString (SourceText l.written) s)

-- | A name put where a placeholder was: in its namespace's syntax.
inPlaceOf :: RdrName -> RdrName -> RdrName
inPlaceOf p r = case p of
  Unqual o | isDataOcc o || isVarOcc o || isFieldOcc o -> exprName r
  _ -> typeName r

-- | Whether some placeholder is left.
hasPlaceholder :: (Data a) => a -> Bool
hasPlaceholder x = case cast x of
  Just r -> isJust (placeholderIndex r)
  Nothing
    | noSyntaxInside x -> False
    | otherwise -> or (gmapQ hasPlaceholder x)
