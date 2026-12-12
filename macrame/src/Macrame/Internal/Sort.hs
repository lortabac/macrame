-- | Sorts: what the signature of a macro says about its parameters and
-- its result. Pure.
module Macrame.Internal.Sort
  ( -- * Sorts
    Leaf (..),
    SortVariable (..),
    Sort (..),
    MacroSort (..),
    Result (..),
    arity,
    hasVariables,
    macroHasVariables,

    -- * Shapes
    ShapeDecl (..),
    Tag (..),

    -- * Rendering
    pprSort,
    pprMacroSort,
    pprResult,
  )
where

import GHC.Data.FastString (LexicalFastString (..))
import GHC.Utils.Outputable
  ( SDoc,
    brackets,
    comma,
    ftext,
    hsep,
    parens,
    ppr,
    punctuate,
    text,
    (<+>),
  )
import Macrame.Internal.Scope (Entity (..))

-- | The sorts that generated code is made of.
data Leaf = ExprSort | TySort | VarSort | ConSort | StrSort
  deriving (Eq, Ord, Show)

-- | A type variable in a signature: the signature is polymorphic in it.
-- Equality is by name, so @Macro (a -> a)@ and @Macro (b -> b)@ differ:
-- don't use it to match two sorts.
newtype SortVariable = SortVariable LexicalFastString
  deriving (Eq, Ord)

-- | A sort. @Decls@ is not one: it can only be a 'Result'.
data Sort
  = Leaf Leaf
  | List Sort
  | -- | A tuple of two or more parts.
    Tuple Sort Sort [Sort]
  | Unit
  | -- | @a ::: b@.
    Annotated Sort Sort
  | Macro MacroSort
  | -- | A data type used as a shape.
    Shape Entity
  | Variable SortVariable
  deriving (Eq)

-- | What @Macro (...)@ says: the parameters, then the result.
data MacroSort = MacroSort {parameters :: [Sort], result :: Result}
  deriving (Eq)

-- | The result of a macro.
data Result = Returns Sort | ReturnsDecls
  deriving (Eq)

-- | The number of parameters.
arity :: MacroSort -> Int
arity m = length m.parameters

-- | Whether a sort has a sort variable anywhere.
hasVariables :: Sort -> Bool
hasVariables s = case s of
  Leaf _ -> False
  List x -> hasVariables x
  Tuple a b cs -> any hasVariables (a : b : cs)
  Unit -> False
  Annotated a b -> hasVariables a || hasVariables b
  Macro m -> macroHasVariables m
  Shape _ -> False
  Variable _ -> True

-- | Whether a macro's sort has a sort variable anywhere.
macroHasVariables :: MacroSort -> Bool
macroHasVariables m = any hasVariables m.parameters || inResult
  where
    inResult = case m.result of
      Returns r -> hasVariables r
      ReturnsDecls -> False

-- | A data type read as a shape: its constructors are the tags.
data ShapeDecl = ShapeDecl {name :: Entity, tags :: [Tag]}
  deriving (Eq)

-- | A tag and the sorts of its fields.
data Tag = Tag {name :: Entity, fields :: [Sort]}
  deriving (Eq)

-- | A sort in Haskell type syntax, with unqualified names. Synonyms
-- are already unfolded.
pprSort :: Sort -> SDoc
pprSort s = case s of
  Leaf l -> text $ case l of
    ExprSort -> "Expr"
    TySort -> "Ty"
    VarSort -> "Var"
    ConSort -> "Con"
    StrSort -> "Str"
  List x -> brackets (pprSort x)
  Tuple a b cs -> parens (hsep (punctuate comma (map pprSort (a : b : cs))))
  Unit -> text "()"
  Annotated a b -> operand a <+> text ":::" <+> operand b
  Macro m -> pprMacroSort m
  Shape e -> ppr e.occ
  Variable (SortVariable (LexicalFastString v)) -> ftext v
  where
    operand x = case x of
      Annotated _ _ -> parens (pprSort x)
      _ -> pprSort x

-- | @Macro R@ or @Macro (S1 -> ... -> R)@.
pprMacroSort :: MacroSort -> SDoc
pprMacroSort m = text "Macro" <+> argument
  where
    argument = case m.parameters of
      [] -> case m.result of
        Returns r | not (atomic r) -> parens (pprSort r)
        _ -> pprResult m.result
      ps -> parens (arrows (map pprSort ps ++ [pprResult m.result]))
    arrows = hsep . punctuate (text " ->")
    atomic r = case r of
      Leaf _ -> True
      Variable _ -> True
      List _ -> True
      Tuple {} -> True
      Unit -> True
      Shape _ -> True
      Annotated _ _ -> False
      Macro _ -> False

-- | A result as a type.
pprResult :: Result -> SDoc
pprResult r = case r of
  Returns s -> pprSort s
  ReturnsDecls -> text "Decls"
