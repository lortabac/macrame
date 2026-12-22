-- | Types as signatures write them, and what type names declare. Both
-- GHC syntax and Core types are turned into one small language, so
-- signatures are read the same way from both.
--
-- See Note [Written types].
module Macrame.Internal.Declared
  ( -- * Written types
    Written (..),
    Form (..),
    Head (..),
    fromSigType,
    CoreRead (..),
    fromCoreType,

    -- * Declarations
    Declared (..),
    SynonymDecl (..),
    DataDecl (..),
    Parameters (..),
    Constructor (..),
    declaredFromSyntax,
    Lookup (..),
    tyConDeclared,
    tyConEntity,

    -- * Built-in types
    Builtin (..),
    builtin,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import GHC.Builtin.Types (listTyCon, tupleTyCon, unitTyCon)
import GHC.Core.DataCon
  ( dataConExTyCoVars,
    dataConFieldLabels,
    dataConName,
    dataConOrigArgTys,
    dataConSrcBangs,
    dataConTheta,
  )
import GHC.Core.TyCo.Rep (Type (..), scaledThing)
import GHC.Core.TyCon
  ( TyCon,
    isAbstractTyCon,
    isAlgTyCon,
    isClassTyCon,
    isFamilyTyCon,
    isGadtSyntaxTyCon,
    isPromotedDataCon,
    isTypeDataTyCon,
    isVisibleTyConBinder,
    synTyConDefn_maybe,
    tyConBinders,
    tyConDataCons,
    tyConName,
    tyConStupidTheta,
  )
import GHC.Core.Type (filterOutInvisibleTypes, isManyTy)
import GHC.Data.FastString (LexicalFastString (..))
import GHC.Hs
  ( ConDecl (..),
    GhcPs,
    HsDataDefn (..),
    HsOuterTyVarBndrs (..),
    HsSigType (..),
    HsTupleSort (..),
    HsType (..),
    HsWildCardBndrs (..),
    LHsQTyVars (..),
    LHsSigType,
    LHsSigWcType,
    LHsType,
    TyClDecl,
    hsTyVarBndrFlag,
    isHsBndrInvisible,
  )
import GHC.Hs qualified as Hs
import GHC.Parser.Annotation (LocatedN, locA)
import GHC.Settings.Constants (mAX_TUPLE_SIZE)
import GHC.Types.Basic (Boxity (..))
import GHC.Types.Name (Name, getOccName, nameModule, nameOccName)
import GHC.Types.Name.Occurrence
  ( OccName,
    isSymOcc,
    isTcOcc,
    isTvOcc,
    mkDataOccFS,
    occNameFS,
  )
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), SrcSpan, unLoc)
import GHC.Types.Var (FunTyFlag (..), TyVar, binderVar)
import GHC.Unit.Module (Module)
import GHC.Utils.Lexeme (isLexCon)
import GHC.Utils.Outputable
  ( SDoc,
    brackets,
    comma,
    defaultSDocContext,
    ftext,
    hsep,
    parens,
    ppr,
    punctuate,
    showSDocOneLine,
    text,
    (<+>),
  )
import Language.Haskell.Syntax.Decls (DataDefnCons (..), isTypeDataDefnCons)
import Macrame.Internal.Compat
  ( ConField (..),
    ConFields (..),
    bangMarked,
    binderName,
    h98Fields,
    plainArrow,
  )
import Macrame.Internal.Diagnostic (ShapeProblem (..))
import Macrame.Internal.Resolve (Fallback (..), Resolved (..))
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Macrame.Internal.Sort (SortVariable (..))

{- Note [Written types]

A signature comes from syntax in its own module. In other modules it
comes from the type of the stub, in Core. Synonyms and data types also
come from syntax when local, and from Core when imported. So both are
turned into Written first, and one reader reads them all.

- Parentheses and doc comments are dropped.
- Synonyms are not unfolded here. The reader does that.
- A head is a name written in this module, with what the plugin
  resolved it to; a name from Core; or a type variable.
- Core types keep their synonyms (no coreView). Only the visible
  arguments of a type constructor are kept, so a poly-kinded synonym
  has the same arguments as in syntax.
- A Written keeps its span and how it shows, so errors point at what
  the user wrote. Core types have no span.
- Forms no sort can have keep their parts, only so that the names in
  them can be found.
-}

-- | A type, as written or as Core gives it. See Note [Written types].
data Written = Written
  { -- | Nothing for a Core type.
    at :: Maybe SrcSpan,
    shown :: SDoc,
    form :: Form
  }

-- | The form of a type. The last three keep their parts only to find
-- the names in them.
data Form
  = Apply Head [Written]
  | ListOf Written
  | -- | @()@.
    UnitOf
  | -- | A tuple of two or more parts.
    TupleOf Written Written [Written]
  | -- | A plain arrow @a -> b@.
    Arrow Written Written
  | -- | A type with a @forall@.
    Forall [Written]
  | -- | A type with a context, @C => t@.
    Context [Written]
  | -- | Anything else: literals, kind signatures, promoted lists, @*@,
    -- wildcards, unboxed types, splices, bangs, linear arrows, @\@k@.
    Unsupported [Written]

-- | The head of an application.
data Head
  = -- | A name written in this module.
    Source Resolved
  | -- | A type constructor from Core.
    Interface Entity
  | -- | A type variable of the signature or of a synonym.
    TypeVariable SortVariable

-- | A type as written in this module. The function resolves a name
-- where it is written. A type name it can't find that could be a
-- constructor gets a fallback: see Note [Fallback spellings] in
-- "Macrame.Internal.Resolve".
fromHsType :: (LocatedN RdrName -> Resolved) -> LHsType GhcPs -> Written
fromHsType res lt@(L l t) = case t of
  HsParTy _ x -> fromHsType res x
  HsDocTy _ x _ -> fromHsType res x
  _ -> Written {at = Just (locA l), shown = oneLine (ppr lt), form}
  where
    go = fromHsType res
    form = case t of
      _ | Just (a, b) <- plainArrow t -> Arrow (go a) (go b)
      HsForAllTy {hst_body = b} -> Forall [go b]
      HsQualTy {hst_ctxt = L _ cx, hst_body = b} -> Context (map go cx ++ [go b])
      HsTyVar _ _ n -> named n []
      HsAppTy _ f x -> case (go f).form of
        Apply h as -> Apply h (as ++ [go x])
        _ -> Unsupported [go f, go x]
      HsOpTy _ _ a op b -> named op [go a, go b]
      HsListTy _ x -> ListOf (go x)
      HsTupleTy _ HsBoxedOrConstraintTuple xs -> case xs of
        [] -> UnitOf
        [x] -> (go x).form
        a : b : cs -> TupleOf (go a) (go b) (map go cs)
      -- Parts of forms no sort can have, for their names.
      HsTupleTy _ HsUnboxedTuple xs -> Unsupported (map go xs)
      HsSumTy _ xs -> Unsupported (map go xs)
      HsKindSig _ x k -> Unsupported [go x, go k]
      HsAppKindTy _ f k -> Unsupported [go f, go k]
      HsExplicitListTy _ _ xs -> Unsupported (map go xs)
      HsIParamTy _ _ x -> Unsupported [go x]
      _ -> Unsupported []
    named n args = case unLoc n of
      Unqual o | isTvOcc o -> Apply (TypeVariable (variable o)) args
      _ -> Apply (Source (withFallback res n)) args

-- | Resolve a name, with a fallback if it needs one.
withFallback :: (LocatedN RdrName -> Resolved) -> LocatedN RdrName -> Resolved
withFallback res n@(L l r) = case (resolved.found, dataSpelling r) of
  (NotInScope, Just d) ->
    resolved {fallback = Just Fallback {name = d, found = (res (L l d)).found}}
  _ -> resolved
  where
    resolved = res n

-- | The same name in the data namespace, if it could be a constructor.
dataSpelling :: RdrName -> Maybe RdrName
dataSpelling r = case r of
  Unqual o | constructorLike o -> Just (Unqual (toData o))
  Qual m o | constructorLike o -> Just (Qual m (toData o))
  _ -> Nothing
  where
    constructorLike o = isTcOcc o && isLexCon (occNameFS o)
    toData o = mkDataOccFS (occNameFS o)

-- | The type of a signature. An explicit outer @forall@ is 'Forall'.
fromSigType :: (LocatedN RdrName -> Resolved) -> LHsSigWcType GhcPs -> Written
fromSigType res HsWC {hswc_body = L l s@HsSig {sig_bndrs = bndrs, sig_body = body}} =
  case bndrs of
    HsOuterExplicit {} ->
      Written
        { at = Just (locA l),
          shown = oneLine (ppr s),
          form = Forall [fromHsType res body]
        }
    HsOuterImplicit {} -> fromHsType res body

-- | A Core type turned into a Written, with the type constructors met
-- in it.
data CoreRead = CoreRead {written :: Written, met :: [TyCon]}

-- | A Core type. See Note [Written types].
fromCoreType :: Type -> CoreRead
fromCoreType ty =
  CoreRead
    { written = Written {at = Nothing, shown = coreShown ty form, form},
      met = concatMap (.met) parts ++ own
    }
  where
    -- The form, the parts read, and the type constructor at the head.
    (form, parts, own) = case ty of
      FunTy {ft_af = FTF_T_T, ft_mult = m, ft_arg = a, ft_res = r}
        | isManyTy m ->
            let ra = fromCoreType a
                rr = fromCoreType r
             in (Arrow ra.written rr.written, [ra, rr], [])
      FunTy {} -> (Unsupported [], [], [])
      TyConApp tc args ->
        let rs = map fromCoreType (filterOutInvisibleTypes tc args)
         in (Apply (Interface (tyConEntity tc)) (map (.written) rs), rs, [tc])
      AppTy f x ->
        let rf = fromCoreType f
            rx = fromCoreType x
         in case rf.written.form of
              Apply h as -> (Apply h (as ++ [rx.written]), [rf, rx], [])
              _ -> (Unsupported [], [], [])
      TyVarTy v -> (Apply (TypeVariable (tyVariable v)) [], [], [])
      ForAllTy {} -> (Forall [], [], [])
      _ -> (Unsupported [], [], [])

-- | How a Core type shows: as Haskell syntax, with unqualified names.
coreShown :: Type -> Form -> SDoc
coreShown ty form = case form of
  Apply (Interface e) args -> case (builtin e, args) of
    (Just ListType, [x]) -> brackets x.shown
    (Just UnitType, []) -> text "()"
    (Just (TupleType n), _)
      | length args == n -> parens (hsep (punctuate comma (map (.shown) args)))
    _ -> case args of
      [a, b] | isSymOcc e.occ -> atom a <+> ppr e.occ <+> atom b
      _ -> hsep (ppr e.occ : map atom args)
  Apply (TypeVariable (SortVariable (LexicalFastString v))) args ->
    hsep (ftext v : map atom args)
  Arrow a b -> atom a <+> text "->" <+> b.shown
  _ -> oneLine (ppr ty)
  where
    atom w = case w.form of
      Apply (Interface e) (_ : _) | bracketed e -> w.shown
      Apply _ (_ : _) -> parens w.shown
      Arrow _ _ -> parens w.shown
      _ -> w.shown
    bracketed e = case builtin e of
      Just ListType -> True
      Just (TupleType _) -> True
      _ -> False

-- | A document on one line, as plain text.
oneLine :: SDoc -> SDoc
oneLine = text . showSDocOneLine defaultSDocContext

-- | The entity of a type constructor.
tyConEntity :: TyCon -> Entity
tyConEntity tc = nameEntity (tyConName tc)

nameEntity :: Name -> Entity
nameEntity n = Entity {home = nameModule n, occ = nameOccName n}

variable :: OccName -> SortVariable
variable o = SortVariable (LexicalFastString (occNameFS o))

tyVariable :: TyVar -> SortVariable
tyVariable = variable . getOccName

-- Declarations

-- | What a type name declares.
data Declared
  = Synonym SynonymDecl
  | DataType DataDecl
  | -- | A class, a family, a @type data@, a primitive type, a promoted
    -- constructor, or anything else that is not a data type.
    NotAType
  | -- | An abstract type, as a boot file's @data T@ declares it. Its
    -- constructors are unknown.
    SourceOnly
  | -- | The lookup failed. GHC fails on it too.
    Unavailable
  | -- | A type of the module being compiled that its source does not
    -- declare: a splice or an expansion defines it. Only Core, through
    -- a boot file, can name one.
    NotInSource

-- | A type synonym.
data SynonymDecl = SynonymDecl
  { -- | The visible parameters. Nothing for a wildcard binder.
    parameters :: [Maybe SortVariable],
    rhs :: Written
  }

-- | A @data@ or @newtype@ declaration.
data DataDecl = DataDecl
  { parameters :: Parameters,
    -- | Why it can't be a shape, other than type parameters, in a
    -- fixed order. Empty if it can.
    flaws :: [ShapeProblem],
    -- | The constructors with positional fields.
    constructors :: [Constructor]
  }

-- | Whether a data type has type parameters, so it takes arguments.
-- Type parameters come first among the reasons it can't be a shape.
data Parameters
  = NoParameters
  | HasParameters
  | -- | It depends on its kind signature, written in this module. The
    -- kind may name a synonym, so the reader unfolds it: an arrow, a
    -- @forall@, a context or a kind variable means parameters, as in
    -- Core.
    KindOf Written

-- | A constructor and the types of its fields.
data Constructor = Constructor {name :: Entity, fields :: [Written]}

-- | What a local declaration declares. The module is the one being
-- compiled. The function resolves a name where it is written. The
-- standalone kind signature of the declaration comes too, if any.
declaredFromSyntax ::
  Module ->
  (LocatedN RdrName -> Resolved) ->
  Maybe (LHsSigType GhcPs) ->
  TyClDecl GhcPs ->
  Declared
declaredFromSyntax here res standalone d = case d of
  Hs.SynDecl {Hs.tcdTyVars = HsQTvs {hsq_explicit = bs}, Hs.tcdRhs = rhs} ->
    Synonym
      SynonymDecl
        { parameters =
            [ variable . rdrNameOcc <$> binderName b
            | b <- bs,
              not (isHsBndrInvisible (hsTyVarBndrFlag (unLoc b)))
            ],
          rhs = fromHsType res rhs
        }
  Hs.DataDecl
    { Hs.tcdTyVars = HsQTvs {hsq_explicit = bs},
      Hs.tcdDataDefn = HsDataDefn {dd_ctxt = ctxt, dd_kindSig = kind, dd_cons = cons}
    }
      | isTypeDataDefnCons cons -> NotAType
      | otherwise ->
          DataType
            DataDecl
              { parameters,
                flaws =
                  [HasContext | hasConstraints ctxt]
                    ++ [GadtConstructor | any isGadt cs]
                    ++ [ExistentialConstructor | any existential cs]
                    ++ [RecordSyntax | any isRecord h98]
                    ++ [OperatorConstructor | any (isSymOcc . conOcc) cs]
                    ++ [StrictnessMarks | any (any (.marked) . conFields) h98],
                constructors =
                  [ Constructor
                      { name = Entity here (conOcc c),
                        fields = map (fromHsType res . (.ty)) (conFields f)
                      }
                  | (c, f) <- zip cs h98,
                    not (isRecord f)
                  ]
              }
      where
        parameters
          | not (null bs) = HasParameters
          | Just (L _ HsSig {sig_bndrs = bndrs, sig_body = k}) <- standalone =
              case bndrs of
                HsOuterExplicit {} -> HasParameters
                HsOuterImplicit {} -> KindOf (fromHsType res k)
          | Just k <- kind = KindOf (fromHsType res k)
          | otherwise = NoParameters
  _ -> NotAType
  where
    -- A context with no constraint, like @() =>@, is no context: Core
    -- doesn't keep it.
    hasConstraints = maybe False (not . null . unLoc)
    cs = case d of
      Hs.DataDecl {Hs.tcdDataDefn = HsDataDefn {dd_cons = c}} -> map unLoc (consList c)
      _ -> []
    h98 = [h98Fields args | ConDeclH98 {con_args = args} <- cs]
    isGadt c = case c of
      ConDeclGADT {} -> True
      _ -> False
    existential c = case c of
      ConDeclH98 {con_ex_tvs = tvs, con_mb_cxt = cx} ->
        not (null tvs) || hasConstraints cx
      _ -> False
    isRecord f = case f of
      RecordFields _ -> True
      _ -> False
    conFields f = case f of
      Positional xs -> xs
      Infix a b -> [a, b]
      RecordFields _ -> []
    conOcc :: ConDecl GhcPs -> OccName
    conOcc c = case c of
      ConDeclH98 {con_name = n} -> rdrNameOcc (unLoc n)
      ConDeclGADT {con_names = n :| _} -> rdrNameOcc (unLoc n)

-- | The constructors of a data definition.
consList :: DataDefnCons a -> [a]
consList c = case c of
  NewTypeCon x -> [x]
  DataTypeCons _ xs -> xs

-- | What a type constructor declares, with the type constructors met
-- in its right side or fields.
data Lookup = Lookup {declares :: Declared, met :: [TyCon]}

-- | What a type constructor from Core declares. A data type that can't
-- be a shape meets no type constructor: its fields are never read.
tyConDeclared :: TyCon -> Lookup
tyConDeclared tc
  | Just (_, rhs) <- synTyConDefn_maybe tc =
      let r = fromCoreType rhs
       in Lookup
            { declares =
                Synonym
                  SynonymDecl
                    { parameters =
                        [ Just (tyVariable (binderVar b))
                        | b <- tyConBinders tc,
                          isVisibleTyConBinder b
                        ],
                      rhs = r.written
                    },
              met = r.met
            }
  -- Before the abstract check: a boot file's class is abstract too.
  | isClassTyCon tc
      || isFamilyTyCon tc
      || isTypeDataTyCon tc
      || isPromotedDataCon tc =
      Lookup {declares = NotAType, met = []}
  | isAbstractTyCon tc = Lookup {declares = SourceOnly, met = []}
  | not (isAlgTyCon tc) = Lookup {declares = NotAType, met = []}
  | otherwise =
      Lookup
        { declares = DataType DataDecl {parameters, flaws, constructors},
          met =
            if null flaws && not hasParameters
              then concatMap (.met) (concat converted)
              else []
        }
  where
    hasParameters = not (null (tyConBinders tc))
    parameters = if hasParameters then HasParameters else NoParameters
    dcs = tyConDataCons tc
    flaws =
      [HasContext | not (null (tyConStupidTheta tc))]
        ++ [GadtConstructor | isGadtSyntaxTyCon tc]
        ++ [ ExistentialConstructor
           | any (\dc -> not (null (dataConExTyCoVars dc) && null (dataConTheta dc))) dcs
           ]
        ++ [RecordSyntax | any (not . null . dataConFieldLabels) dcs]
        ++ [OperatorConstructor | any (isSymOcc . getOccName) dcs]
        ++ [StrictnessMarks | any (any bangMarked . dataConSrcBangs) dcs]
    converted = [map (fromCoreType . scaledThing) (dataConOrigArgTys dc) | dc <- dcs]
    constructors =
      [ Constructor {name = nameEntity (dataConName dc), fields = map (.written) rs}
      | (dc, rs) <- zip dcs converted
      ]

-- Built-in types

-- | A type with its own syntax: @[a]@, @()@ and tuples.
data Builtin = ListType | UnitType | TupleType Int

-- | Whether an entity is a built-in type. Prefix forms like @[] a@,
-- @(,) a b@ and @List a@ name the same entities.
builtin :: Entity -> Maybe Builtin
builtin e
  | e == tyConEntity listTyCon = Just ListType
  | e == tyConEntity unitTyCon = Just UnitType
  | otherwise =
      lookup
        e
        [(tyConEntity (tupleTyCon Boxed n), TupleType n) | n <- [2 .. mAX_TUPLE_SIZE]]
