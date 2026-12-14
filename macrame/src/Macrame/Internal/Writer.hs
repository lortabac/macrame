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
  ( GhcPs,
    HsDecl (..),
    HsExpr (..),
    HsLit (..),
    HsTupArg (..),
    HsTupleSort (..),
    HsTyLit (..),
    HsType (..),
    HsUntypedSplice (..),
    LHsDecl,
    LHsExpr,
    LHsType,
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
  )
import GHC.Types.Name.Reader (RdrName (..))
import GHC.Types.SourceText (IntegralLit (..), SourceText (..))
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
import GHC.Utils.Lexeme (isLexCon, isLexVarId)
import Language.Haskell.Syntax.Extension (noExtField)
import Macrame.Internal.Regroup (Origin (..), Sourced (..), regroupDecls)
import Macrame.Internal.Term
  ( Code,
    Hole (..),
    Identifier (..),
    Literal (..),
    LiteralValue (..),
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
  Ident i -> Just (located (HsVar noExtField (name i.at (exprName i.name))))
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
  Code c -> case c.syntax of
    ExprSyntax e -> filled c e
    TySyntax _ -> Nothing
    DeclsSyntax _ -> Nothing
  where
    located = L (noAnnSrcSpan t.at)
    cons = Exact consDataConName
    sigType ty =
      mkHsWildCardBndrs (L (noAnnSrcSpan (getLocA ty)) (mkHsImplicitSigType ty))

-- | A term as a type.
writeType :: Term -> Maybe (LHsType GhcPs)
writeType t = case t.node of
  Ident i -> Just (located (HsTyVar noAnn NotPromoted (name i.at (typeName i.name))))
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
  Code c -> case c.syntax of
    TySyntax ty -> filled c ty
    ExprSyntax _ -> Nothing
    DeclsSyntax _ -> Nothing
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
-- a name.
fill :: forall a. (Data a) => [Hole] -> a -> Maybe a
fill hs x
  -- A whole list, so a line can become several declarations. All of it
  -- is a macro's output, so all of it counts as generated.
  | Just Refl <- eqT @a @[LHsDecl GhcPs] =
      regroupDecls . map (Sourced Generated) . concat <$> traverse decl x
  | Just Refl <- eqT @a @(LHsExpr GhcPs) = case unLoc x of
      HsVar _ (L _ r) | Just n <- placeholderIndex r -> asOneExpr =<< hole n
      _ -> gmapM (fill hs) x
  | Just Refl <- eqT @a @(LHsType GhcPs) = case unLoc x of
      HsTyVar _ _ (L _ r) | Just n <- placeholderIndex r -> asOneType =<< hole n
      _ -> gmapM (fill hs) x
  -- A pattern variable takes a name (the name case below puts it in)
  -- or a string. Any other term gives Nothing.
  | Just Refl <- eqT @a @(LPat GhcPs) = case unLoc x of
      VarPat _ (L _ r) | Just n <- placeholderIndex r -> do
        t <- hole n
        case t.node of
          Ident _ -> gmapM (fill hs) x
          Lit l | StringLit s <- l.value -> Just (L (noAnnSrcSpan t.at) (stringPat l s))
          _ -> Nothing
      _ -> gmapM (fill hs) x
  -- The name keeps the argument's location.
  | Just Refl <- eqT @a @(LocatedN RdrName) = case x of
      L _ r | Just n <- placeholderIndex r -> do
        t <- hole n
        case t.node of
          Ident i -> Just (L (noAnnSrcSpan i.at) (inPlaceOf r i.name))
          _ -> Nothing
      _ -> Just x
  | noSyntaxInside x = Just x
  | otherwise = gmapM (fill hs) x
  where
    hole n = (.term) <$> listToMaybe (drop n hs)
    decl d = case lineHole d of
      Just h -> writeDecls h.term
      Nothing -> pure <$> fill hs d
    lineHole d = case unLoc d of
      SpliceD _ (SpliceDecl _ (L _ (HsUntypedSpliceExpr _ e)) BareSplice)
        | HsVar _ (L _ r) <- unLoc e,
          Just n <- placeholderIndex r,
          h : _ <- drop n hs,
          LineSite <- h.site ->
            Just h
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
