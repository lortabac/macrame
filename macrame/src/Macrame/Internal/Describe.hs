-- | The type named after @descOf@: resolving it, and reading the local
-- declarations @descOf@ describes.
--
-- See Note [Describing a type].
module Macrame.Internal.Describe
  ( -- * The type name
    typeLookup,
    resolveType,
    typeArriving,

    -- * Descriptions
    describeModule,

    -- * Internal

    -- | Exported for the unit tests.
    Accepted (..),
    Constructor (..),
    accepted,
    readDeclaration,
    fieldUseSpans,
  )
where

import Data.Data (Data, gmapQ)
import Data.Functor.Compose (Compose (..))
import Data.IORef (IORef)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Typeable (cast)
import GHC.Hs
  ( ConDecl (..),
    FamilyDecl (..),
    GhcPs,
    HsDataDefn (..),
    HsDecl (..),
    LHsQTyVars (..),
    LHsType,
    TyClDecl (..),
    tyClDeclLName,
  )
import GHC.Hs qualified as Hs
import GHC.Parser.Annotation (LocatedN, getLocA)
import GHC.Types.Name.Occurrence (OccName, isSymOcc, mkTcOccFS, occNameFS)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc (GenLocated (..), RealSrcSpan, SrcSpan (..), unLoc)
import GHC.Unit.Module (Module)
import Language.Haskell.Syntax.Decls (DataDefnCons (..), isTypeDataDefnCons)
import Macrame.Internal.Check (TypeLookup (..), TypeResolution (..), TypeVerdict (..))
import Macrame.Internal.Compat
  ( ConField (..),
    ConFields (..),
    RecordField (..),
    h98Fields,
  )
import Macrame.Internal.Description
  ( Constructors (..),
    Description (..),
    posConTag,
    recConTag,
  )
import Macrame.Internal.Diagnostic
  ( DeclarationKind (..),
    UnknownTypeReason (..),
    UnsupportedFeature (..),
  )
import Macrame.Internal.Reader (Got (..), Tags, readTypeWith)
import Macrame.Internal.Resolve (Resolved (..), Segment, resolveAt, segmentOf)
import Macrame.Internal.Scope (Entity (..), Resolution (..), resolve)
import Macrame.Internal.Tags
  ( NameUse (..),
    TagContext (..),
    TagTable,
    recordResolved,
    tagLookup,
  )
import Macrame.Internal.Term
  ( IdentSource (..),
    Identifier (..),
    Meaning (..),
    Node (..),
    Term (..),
    Use (..),
    WrittenAs (..),
    noSyntaxInside,
  )
import Macrame.Internal.Walk (TypeUse (..), typeUse)

{- Note [Describing a type]

descOf takes a data or newtype of this module: ordinary syntax, no
type parameters, no context, constructors named by identifiers. Kind
signatures, deriving, docs, strictness marks and UNPACK are ignored.
a, b :: Int is two fields. C {} is a PosCon with no fields.

1. Check: the name after descOf is resolved as a type in its segment
   and the declaration is looked at. Errors go at the name, before
   expansion. The answer is compared with GHC later. A name that
   arrives during expansion is resolved then: see Note [Expansion] in
   "Macrame.Internal.Expand".
2. After the checks, if the module, or a body it loads, names descOf,
   every declaration descOf accepts is read into a [Constr] term. All
   of them, since a name can also arrive during expansion. A field type
   that doesn't read (a bad :@ chain) is kept as errors, reported once
   when read.

A use in a field type is an outermost use on its own. Its checked term
goes in the description as it is. An unchecked one (of a suspended
macro) goes in with no arguments, and expansion abandons the use that
reads it, which then gets a stand-in (see Note [Stand-ins] in
"Macrame.Internal.Expand"). Field uses are expanded first: see
Note [Expansion] in "Macrame.Internal.Expand".

The term is instantiated at the type name, with no bindings.
-}

-- * The type name

-- | Resolve the name after descOf as a type, in the scope of a
-- segment, and check that it names a declaration descOf accepts. The
-- answer goes to the table, to compare with GHC.
typeLookup :: TagContext -> IORef TagTable -> Segment -> LocatedN RdrName -> IO TypeLookup
typeLookup cx ref seg n = do
  let r = resolveType cx seg n
  recordResolved ref OnlyCompared r.resolved
  pure (TypeNamed r.verdict)

-- | Resolve a type name that arrives during expansion, in the segment
-- of its span. A built name is at its outermost use.
typeArriving :: TagContext -> LocatedN RdrName -> TypeResolution
typeArriving cx n = resolveType cx (segmentOf cx.splices (getLocA n)) n

-- | Resolve the name after descOf as a type, in the scope of a segment,
-- and say what it names. Pure: expansion calls it too.
resolveType :: TagContext -> Segment -> LocatedN RdrName -> TypeResolution
resolveType cx seg (L l r) = TypeResolution {verdict, resolved}
  where
    -- An argument written in an expression is parsed as a constructor.
    n = L l (asType r)
    resolved = resolveAt cx.scopes seg n
    verdict = case resolved.found of
      NotInScope
        | Found e <- resolve (NonEmpty.last cx.scopes) (unLoc n),
          e.home == cx.here ->
            TypeNotFound DeclaredAfterSplice
        | otherwise -> TypeNotFound NotDeclared
      Ambiguous e es -> TypeAmbiguous e es
      Found e
        | e.home /= cx.here -> TypeNotLocal e
        | otherwise -> localType e
    at = getLocA (L l r)
    localType e = case declarationOf cx.decls e.occ of
      Just (s, d) -> case accepted d of
        Right _ -> IsLocalType e
        Left f -> TypeUnsupported s f
      Nothing -> case nestedOf cx.decls e.occ of
        Just (s, k) -> TypeUnsupported s (NotDataDeclaration k)
        Nothing -> TypeUnsupported at (NotDataDeclaration OtherDeclaration)

-- | The same name in the type namespace.
asType :: RdrName -> RdrName
asType r = case r of
  Unqual o -> Unqual (mkTcOccFS (occNameFS o))
  Qual m o -> Qual m (mkTcOccFS (occNameFS o))
  _ -> r

-- | The top-level type declaration of a name, and its span.
declarationOf :: [Hs.LHsDecl GhcPs] -> OccName -> Maybe (SrcSpan, TyClDecl GhcPs)
declarationOf ds o =
  listToMaybe
    [ (getLocA ld, d)
    | ld@(L _ (TyClD _ d)) <- ds,
      rdrNameOcc (unLoc (tyClDeclLName d)) == o
    ]

-- | A type name declared inside a top-level declaration: an associated
-- family of a class, or a constructor of a @type data@.
nestedOf :: [Hs.LHsDecl GhcPs] -> OccName -> Maybe (SrcSpan, DeclarationKind)
nestedOf ds o = listToMaybe (concatMap inside ds)
  where
    inside ld = case unLoc ld of
      TyClD _ ClassDecl {tcdATs = ats} ->
        [ (getLocA lf, familyKind f)
        | lf@(L _ f) <- ats,
          rdrNameOcc (unLoc f.fdLName) == o
        ]
      TyClD _ DataDecl {tcdDataDefn = HsDataDefn {dd_cons = cs}}
        | isTypeDataDefnCons cs,
          any (\c -> o `elem` map rdrNameOcc (conNames c)) (consList cs) ->
            [(getLocA ld, OtherDeclaration)]
      _ -> []
    conNames :: Hs.LConDecl GhcPs -> [RdrName]
    conNames c = case unLoc c of
      ConDeclH98 {con_name = n} -> [unLoc n]
      ConDeclGADT {con_names = ns} -> map unLoc (NonEmpty.toList ns)

-- * Declarations

-- | A declaration descOf accepts: its name and its constructors.
data Accepted = Accepted
  { name :: LocatedN RdrName,
    constructors :: [Constructor]
  }

-- | A constructor of an accepted declaration.
data Constructor = Constructor {name :: LocatedN RdrName, fields :: ConFields}

-- | Whether descOf accepts a declaration. Kind signatures, deriving
-- clauses, docs, strictness marks and UNPACK pragmas play no part.
accepted :: TyClDecl GhcPs -> Either UnsupportedFeature Accepted
accepted d = case d of
  SynDecl {} -> Left (NotDataDeclaration TypeSynonym)
  ClassDecl {} -> Left (NotDataDeclaration ClassDeclaration)
  FamDecl {tcdFam = f} -> Left (NotDataDeclaration (familyKind f))
  DataDecl
    { tcdLName = n,
      tcdTyVars = HsQTvs {hsq_explicit = bs},
      tcdDataDefn = HsDataDefn {dd_ctxt = ctxt, dd_cons = defn}
    }
      | isTypeDataDefnCons defn -> Left (NotDataDeclaration TypeDataDeclaration)
      | not (null bs) -> Left HasTypeParameters
      -- An empty context, @() =>@, is no context.
      | maybe False (not . null . unLoc) ctxt -> Left DatatypeContext
      | any isGadt cs -> Left GadtSyntax
      | c : _ <- [c | c <- h98, c.existential] -> Left (ExistentialVariables c.name)
      | c : _ <- [c | c <- h98, c.context] -> Left (ConstructorContext c.name)
      | c : _ <- [c | c <- h98, isSymOcc (rdrNameOcc c.name)] ->
          Left (ConstructorIsOperator c.name)
      | otherwise ->
          Right
            Accepted
              { name = n,
                constructors =
                  [Constructor {name = c.located, fields = h98Fields c.args} | c <- h98]
              }
      where
        cs = map unLoc (consList defn)
        h98 =
          [ H98
              { located = cn,
                name = unLoc cn,
                existential = not (null tvs),
                context = maybe False (not . null . unLoc) cx,
                args
              }
          | ConDeclH98
              { con_name = cn,
                con_ex_tvs = tvs,
                con_mb_cxt = cx,
                con_args = args
              } <-
              cs
          ]
  where
    isGadt c = case c of
      ConDeclGADT {} -> True
      _ -> False

-- | A constructor in ordinary syntax, as 'accepted' looks at it.
data H98 = H98
  { located :: LocatedN RdrName,
    name :: RdrName,
    -- | With @forall@.
    existential :: Bool,
    -- | With a context, as @Show a => C a@.
    context :: Bool,
    args :: Hs.HsConDeclH98Details GhcPs
  }

-- | Whether a family is a data family.
familyKind :: FamilyDecl GhcPs -> DeclarationKind
familyKind f = case f.fdInfo of
  Hs.DataFamily -> DataFamily
  _ -> TypeFamily

-- | The constructors of a data definition.
consList :: DataDefnCons a -> [a]
consList c = case c of
  NewTypeCon x -> [x]
  DataTypeCons _ xs -> xs

-- | The constructors of an accepted declaration, as a @[Constr]@ term.
-- A use in a field type is the checked term of its span, from the map,
-- or else a use with no arguments: nothing inside it is read. See
-- Note [Describing a type].
readDeclaration ::
  (Applicative m) =>
  Tags m ->
  Module ->
  Map RealSrcSpan Term ->
  Accepted ->
  m (Got Constructors)
readDeclaration tags here checked a =
  getCompose $
    (\cs -> Constructors {term = at (getLocA a.name) (List cs), fieldUses})
      <$> traverse constr a.constructors
  where
    fieldUses = concatMap (fieldUseSpans . fieldTypes . (.fields)) a.constructors
    constr k = case k.fields of
      Positional xs -> positional k.name xs
      Infix x y -> positional k.name [x, y]
      RecordFields rs -> tagged recConTag k.name . concat <$> traverse record rs
    positional c xs = tagged posConTag c <$> traverse (fieldType . (.ty)) xs
    -- A tag applied to a constructor's name and a list.
    tagged tag c xs =
      at (getLocA c) (Node (tag (getLocA c)) [ident c, at (getLocA c) (List xs)])
    record r =
      (\t -> [at (getLocA l) (Annotated (ident l) t) | l <- r.labels])
        <$> fieldType r.field.ty
    fieldType = Compose . readTypeWith tags here onUse
    onUse u = case u.at of
      RealSrcSpan s _ | Just t <- Map.lookup s checked -> t
      _ -> bareUse u
    bareUse u =
      at
        u.at
        ( Use
            MkUse
              { expandAt = u.expand,
                macro = identifier u.macro,
                arguments = [],
                written = AsType
              }
        )
    ident n = at (getLocA n) (Ident (identifier n))
    identifier n =
      Identifier
        { name = unLoc n,
          at = getLocA n,
          writtenIn = here,
          referent = Nothing,
          from = FromDescription,
          meaning = NotLookedUp
        }
    at s n = Term {at = s, metadata = [], node = n}

-- | The field types of a constructor.
fieldTypes :: ConFields -> [LHsType GhcPs]
fieldTypes fs = case fs of
  Positional xs -> map (.ty) xs
  Infix x y -> [x.ty, y.ty]
  RecordFields rs -> [r.field.ty | r <- rs]

-- | The spans of the outermost uses inside some syntax.
fieldUseSpans :: (Data a) => a -> [RealSrcSpan]
fieldUseSpans x = case cast x of
  Just lt | Just u <- typeUse lt -> [s | RealSrcSpan s _ <- [u.at]]
  _
    | noSyntaxInside x -> []
    | otherwise -> concat (gmapQ fieldUseSpans x)

-- | Every local declaration that descOf accepts, read, by name. The map
-- has the checked outermost uses by span. Tags in a field type resolve
-- where the declaration is.
describeModule ::
  TagContext -> IORef TagTable -> Map RealSrcSpan Term -> IO (Map OccName Description)
describeModule cx ref checked =
  Map.fromList
    <$> sequenceA
      [ (,) (rdrNameOcc (unLoc a.name)) . describe
          <$> readDeclaration (tags ld) cx.here checked a
      | ld@(L _ (TyClD _ d)) <- cx.decls,
        Right a <- [accepted d]
      ]
  where
    tags ld = tagLookup cx ref (segmentOf cx.splices (getLocA ld))
    describe g = case g of
      Got cs -> Described cs
      Rejected ds -> Undescribable ds
