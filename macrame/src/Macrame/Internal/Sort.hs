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
    freshNameSort,
    freshListSort,

    -- * Sort variables
    macroVariables,
    substitute,
    substituteMacro,
    Fixed (..),
    Match (..),
    matchSort,
    matchResult,

    -- * Shapes
    ShapeDecl (..),
    Tag (..),

    -- * Rendering
    pprSort,
    pprMacroSort,
    pprResult,
  )
where

import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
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

-- | The sorts that generated code is made of, and the sort of a fresh
-- name. No signature can hold 'LocalSort'.
data Leaf = ExprSort | TySort | VarSort | ConSort | StrSort | LocalSort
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

-- | The sort of a fresh name: @Local@.
freshNameSort :: Sort
freshNameSort = Leaf LocalSort

-- | The sort of a fresh list: @[Local]@.
freshListSort :: Sort
freshListSort = List freshNameSort

-- | Whether a sort is @Local@, or a list of it. No other sort holds
-- @Local@: signatures can't name it.
holdsLocal :: Sort -> Bool
holdsLocal s = case s of
  Leaf LocalSort -> True
  List x -> holdsLocal x
  _ -> False

-- * Sort variables

-- | The variables of a macro's sort, in order of first appearance
-- (parameters, then result), each once.
macroVariables :: MacroSort -> [SortVariable]
macroVariables m = nub (concatMap variablesOf m.parameters ++ inResult)
  where
    inResult = case m.result of
      Returns r -> variablesOf r
      ReturnsDecls -> []

variablesOf :: Sort -> [SortVariable]
variablesOf s = case s of
  Leaf _ -> []
  List x -> variablesOf x
  Tuple a b cs -> concatMap variablesOf (a : b : cs)
  Unit -> []
  Annotated a b -> variablesOf a ++ variablesOf b
  Macro m -> macroVariables m
  Shape _ -> []
  Variable v -> [v]

-- | Put values in for variables, all at once: a value is never
-- substituted again, so it can hold a variable spelled like one in the
-- map. Variables not in the map stay.
substitute :: Map SortVariable Sort -> Sort -> Sort
substitute vs s = case s of
  Leaf _ -> s
  List x -> List (go x)
  Tuple a b cs -> Tuple (go a) (go b) (map go cs)
  Unit -> s
  Annotated a b -> Annotated (go a) (go b)
  Macro m -> Macro (substituteMacro vs m)
  Shape _ -> s
  Variable v -> Map.findWithDefault s v vs
  where
    go = substitute vs

-- | 'substitute' on a macro's sort.
substituteMacro :: Map SortVariable Sort -> MacroSort -> MacroSort
substituteMacro vs m =
  MacroSort
    { parameters = map (substitute vs) m.parameters,
      result = case m.result of
        Returns r -> Returns (substitute vs r)
        ReturnsDecls -> ReturnsDecls
    }

-- | A variable and the value a term gives it.
data Fixed = Fixed {variable :: SortVariable, value :: Result}
  deriving (Eq)

-- | What matching a parameter sort with a known sort gives: the values
-- of the variables, or a clash.
data Match = Matched [Fixed] | Clash
  deriving (Eq)

-- | Both matches. One clash makes the whole a clash.
instance Semigroup Match where
  a <> b = case (a, b) of
    (Matched xs, Matched ys) -> Matched (xs ++ ys)
    _ -> Clash

instance Monoid Match where
  mempty = Matched []

-- | Match a parameter sort (left) with a known sort (right). On the
-- left, every variable is one to fix. On the right, variables are
-- values like any other sort. A variable never stands for @Local@: that
-- is a clash.
--
-- Variables compare by name, so use this only on the sorts of one
-- signature.
matchSort :: Sort -> Sort -> Match
matchSort p k = case (p, k) of
  (Variable v, _)
    | holdsLocal k -> Clash
    | otherwise -> Matched [Fixed v (Returns k)]
  (List a, List b) -> matchSort a b
  (Tuple a b cs, Tuple x y zs)
    | length cs == length zs -> mconcat (zipWith matchSort (a : b : cs) (x : y : zs))
  (Annotated a b, Annotated x y) -> matchSort a x <> matchSort b y
  (Macro m, Macro n)
    | length m.parameters == length n.parameters ->
        mconcat (zipWith matchSort m.parameters n.parameters)
          <> matchResult m.result n.result
  _
    | p == k -> Matched []
    | otherwise -> Clash

-- | 'matchSort' on results. A bare variable can be fixed to @Decls@.
matchResult :: Result -> Result -> Match
matchResult p k = case (p, k) of
  (Returns a, Returns b) -> matchSort a b
  (Returns (Variable v), ReturnsDecls) -> Matched [Fixed v ReturnsDecls]
  (ReturnsDecls, ReturnsDecls) -> Matched []
  _ -> Clash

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
    LocalSort -> "Local"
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
