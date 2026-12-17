-- | A module's macro table: what another module needs to use its
-- macros. Built when the module is parsed, written to its interface as
-- a module annotation (or kept in memory, without code generation),
-- read back by module identity. Pure.
--
-- See Note [Macro tables].
module Macrame.Internal.Table
  ( -- * Tables
    Stored (..),
    StoredMacro (..),
    StoredClause (..),
    StoredName (..),
    NameSpaceTag (..),
    StoredReference (..),
    WrittenSpace (..),
    StoredResolution (..),
    StoredEntity (..),
    EntitySpace (..),
    Extensions,

    -- * Building
    Ready (..),
    tableOf,
    storedName,
    writtenName,
    spaceTag,
    storedExtensions,
    withExtensions,
    withReferences,

    -- * Encoding
    formatNumber,
    encode,
    decode,

    -- * Annotations
    annotation,
    fromAnnotations,

    -- * Packed tables
    Packed,
    pack,
    unpack,
    packedBytes,
  )
where

import Data.Array.Byte (ByteArray)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Word (Word8)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (unpackFS)
import GHC.Driver.DynFlags (DynFlags (..))
import GHC.Exts qualified as Exts
import GHC.LanguageExtensions (Extension)
import GHC.Serialized (deserializeWithData, serializeWithData, toSerialized)
import GHC.Types.Annotations (AnnEnv, AnnTarget (..), Annotation (..), findAnns)
import GHC.Types.Name.Occurrence (isDataOcc, isTcOcc, occNameString)
import GHC.Types.Name.Reader (RdrName (..), rdrNameOcc)
import GHC.Types.SrcLoc
  ( SrcSpan (..),
    isSubspanOf,
    srcSpanFile,
    srcSpanStartCol,
    srcSpanStartLine,
  )
import GHC.Unit.Module (Module, moduleName, moduleNameString, moduleUnit, unitString)
import Macrame.Internal.Clause (Definition (..), Equation (..), sourceText)
import Macrame.Internal.Resolve (Resolved (..))
import Macrame.Internal.Scope (Entity (..), Resolution (..))
import Text.Read (readMaybe)

{- Note [Macro tables]

A module that uses a macro of another module needs its clauses. GHC
keeps no source of other modules, so each module stores its own: the
exact source text of each clause, where it starts, the extensions the
module was parsed with, and the tags and macro names each clause
resolved, by identity (unit, module, name). The using module parses
the text again with those extensions, and looks those names up in what
was stored, not in its own scope: names in a macro body mean what they
mean where the macro is defined. The other names of each clause are
stored too, with what GHC found for them after renaming (references):
see Note [Names resolved where they are written] in
"Macrame.Internal.References".

The table goes to the interface as a module annotation whose value is
the encoded table, built here: GHC runs no code for it, unlike an ANN
pragma (which runs code). Every module the plugin compiles stores one,
empty if it defines no macro. Without code generation GHC drops the
annotation: the table is then kept in memory, packed as the same
bytes. See Note [Without code generation] in "Macrame.Internal.NoCode".

The encoding is 'show' and 'read' of the table, behind a header line.
Strings are all GHC's serialiser has to handle, and they need no
instance on GHC's types. 'formatNumber' tells the encodings apart: a
table written by another build reads as no table at all.
-}

-- | A module's table.
data Stored = Stored
  { -- | The extensions the module was parsed with, as 'show' gives
    -- them.
    extensions :: Extensions,
    -- | Every ready macro, exported or not. May be empty.
    macros :: [StoredMacro]
  }
  deriving (Eq, Show, Read)

-- | One macro.
data StoredMacro = StoredMacro
  { name :: String,
    -- | Whether the clauses cover every argument, as the defining
    -- module judged it. Stored so that a using module need not judge
    -- it again.
    complete :: Bool,
    -- | In order.
    clauses :: NonEmpty StoredClause
  }
  deriving (Eq, Show, Read)

-- | One clause, @macro name pats = body@.
data StoredClause = StoredClause
  { -- | Where the clause starts, as the user's file names it. Under CPP
    -- that is the original file.
    file :: String,
    line :: Int,
    col :: Int,
    -- | The exact source of the clause (after CPP, if any).
    text :: String,
    -- | The tags and macro names the clause resolved.
    names :: [StoredName],
    -- | The other names of its body, looked up where it was written.
    references :: [StoredReference]
  }
  deriving (Eq, Show, Read)

-- | A name of a body, looked up where it was written: found or
-- ambiguous. Names not in scope are not stored.
data StoredReference = StoredReference
  { -- | As written: @insert@, @Map.insert@.
    written :: String,
    writtenSpace :: WrittenSpace,
    resolution :: StoredResolution
  }
  deriving (Eq, Show, Read)

-- | The name space a name was looked up in. A field label is a value
-- to the parser; the lookup tells them apart, with the constructor of
-- the construction or pattern it is in, if any, as written. A binder
-- of an instance (a method, its signature, an associated type) is
-- looked up among the members of the instance's class, as written.
data WrittenSpace
  = WrittenValue
  | WrittenField (Maybe String)
  | WrittenConstructor
  | WrittenType
  | WrittenMember (Maybe String)
  deriving (Eq, Ord, Show, Read)

-- | What a name was where it was written.
data StoredResolution
  = Refers StoredEntity
  | AmbiguousAmong StoredEntity (NonEmpty StoredEntity)
  deriving (Eq, Show, Read)

-- | An entity with GHC's name space, so an original name can be made.
data StoredEntity = StoredEntity
  { unit :: String,
    home :: String,
    occ :: String,
    entitySpace :: EntitySpace
  }
  deriving (Eq, Show, Read)

-- | GHC's name space of an entity. A field keeps the first constructor
-- of its record, as GHC does.
data EntitySpace = ValueSpace | FieldSpace String | ConstructorSpace | TypeSpace
  deriving (Eq, Show, Read)

-- | A name written in a clause, and what it resolved to.
data StoredName = StoredName
  { -- | As it was looked up: @swap@, @L.swap@, @Opt@.
    written :: String,
    space :: NameSpaceTag,
    unit :: String,
    home :: String,
    occ :: String
  }
  deriving (Eq, Show, Read)

-- | The namespace of a stored name. Macro names are variables, tags
-- data constructors.
data NameSpaceTag = VarSpace | DataSpace
  deriving (Eq, Ord, Show, Read)

-- | Bump this whenever the encoding changes.
formatNumber :: Int
formatNumber = 3

-- | The extensions a module was parsed with, each as 'show' gives it.
type Extensions = [String]

-- | A macro to store.
data Ready = Ready {definition :: Definition, complete :: Bool}

-- | The table of a module, from its extensions, its source (the
-- buffer the parser read), its macros, and the names resolved in
-- their clauses.
tableOf :: Extensions -> Maybe String -> [Ready] -> [Resolved] -> Stored
tableOf extensions source ready resolved =
  Stored {extensions, macros = mapMaybe macro ready}
  where
    -- A clause with no source text can't be stored, so neither can
    -- its macro. Parsed clauses always have one.
    macro r =
      (StoredMacro (occNameString r.definition.name) r.complete)
        <$> traverse clause r.definition.equations
    clause eq = case eq.at of
      RealSrcSpan r _ -> do
        t <- sourceText source eq.at
        pure
          StoredClause
            { file = unpackFS (srcSpanFile r),
              line = srcSpanStartLine r,
              col = srcSpanStartCol r,
              text = t,
              names =
                nub
                  [ storedName r'.name e
                  | r' <- resolved,
                    Found e <- [r'.found],
                    r'.at `isSubspanOf` eq.at,
                    -- A type name, after descOf, is never looked up
                    -- again: a name written in another module can't be
                    -- a type of the using one.
                    not (isTcOcc (rdrNameOcc r'.name))
                  ],
              -- Filled after renaming.
              references = []
            }
      UnhelpfulSpan _ -> Nothing

-- | The table with the references of some clauses replaced: by macro
-- name and the clause's place, from 0.
withReferences :: Map (String, Int) [StoredReference] -> Stored -> Stored
withReferences refs s = s {macros = map macro s.macros}
  where
    macro m = m {clauses = NonEmpty.zipWith (clause m.name) (0 :| [1 ..]) m.clauses}
    clause n i c = case Map.lookup (n, i) refs of
      Just rs -> c {references = rs}
      Nothing -> c

-- | The extensions on, as stored.
storedExtensions :: DynFlags -> Extensions
storedExtensions d = map show (EnumSet.toList d.extensionFlags)

-- | The flags with exactly the stored extensions on. Unknown names are
-- dropped.
withExtensions :: Extensions -> DynFlags -> DynFlags
withExtensions xs d =
  d {extensionFlags = EnumSet.fromList [x | x <- everyExtension, show x `elem` xs]}
  where
    everyExtension = [minBound .. maxBound] :: [Extension]

-- | A name as stored: how it was written and what it resolved to.
storedName :: RdrName -> Entity -> StoredName
storedName r e =
  StoredName
    { written = writtenName r,
      space = spaceTag r,
      unit = unitString (moduleUnit e.home),
      home = moduleNameString (moduleName e.home),
      occ = occNameString e.occ
    }

-- | The namespace of a name, as stored.
spaceTag :: RdrName -> NameSpaceTag
spaceTag r = if isDataOcc (rdrNameOcc r) then DataSpace else VarSpace

-- | A name as written: with its qualifier, if any.
writtenName :: RdrName -> String
writtenName r = case r of
  Qual m o -> moduleNameString m ++ "." ++ occNameString o
  _ -> occNameString (rdrNameOcc r)

-- | A table as strings: a header with the format number, then the
-- table as 'show' gives it.
encode :: Stored -> [String]
encode s = [header, show s]

-- | A table from strings. Nothing if another format wrote it.
decode :: [String] -> Maybe Stored
decode ss = case ss of
  [h, body] | h == header -> readMaybe body
  _ -> Nothing

header :: String
header = "macrame-table " ++ show formatNumber

-- | The annotation that holds a module's table.
annotation :: Module -> Stored -> Annotation
annotation m s =
  Annotation
    { ann_target = ModuleTarget m,
      ann_value = toSerialized serializeWithData (encode s)
    }

-- | A module's table, from the annotations GHC gathered. Nothing if
-- it has none.
fromAnnotations :: AnnEnv -> Module -> Maybe Stored
fromAnnotations env m =
  listToMaybe (mapMaybe decode (findAnns deserializeWithData env (ModuleTarget m)))

-- | A table as the bytes an annotation holds. Kept in memory for a
-- module without code generation.
newtype Packed = Packed ByteArray

-- | Pack a table: the bytes of its annotation.
pack :: Stored -> Packed
pack = Packed . Exts.fromList . serializeWithData . encode

-- | Unpack a table. Nothing if another format wrote it.
unpack :: Packed -> Maybe Stored
unpack (Packed b) = decode (deserializeWithData (Exts.toList b))

-- | The bytes, for tests.
packedBytes :: Packed -> [Word8]
packedBytes (Packed b) = Exts.toList b
