# macrame

Macros for Haskell, as a GHC plugin. You define a macro with `macro`
clauses and use it with `expand`. The plugin expands the uses before
GHC checks the module, so the result is plain Haskell.

The full language is described in [SPEC.md](SPEC.md).

## Packages

- `macrame`: the plugin, the sorts for macro signatures (module
  `Macrame`), the built-in macro `descOf`, and shapes that libraries
  share (module `Macrame.Shapes`).
- `macrame-base`: general macros that need nothing outside `base` and
  `macrame` (module `Macrame.Base`).

## Enabling the plugin

Depend on `macrame`, and on `macrame-base` if you use its macros. Then
turn the plugin on for the whole component:

```cabal
  build-depends:
    , macrame
    , macrame-base
  ghc-options:   -fplugin=Macrame
```

or for one file:

```haskell
{-# OPTIONS_GHC -fplugin=Macrame #-}
```

`macrame` must be in `build-depends` even if you only use macros of
another package: GHC loads the plugin from it.

A module that only uses macros imports the macros it uses, and the
shapes and tags it writes at a use, such as `Record` from
`Macrame.Shapes`. It needs no import of sorts. A module that defines
macros imports the sorts of their signatures from `Macrame`. Declaration
and type macros are written as `[d| … |]` and `[t| … |]`, so their
module needs `TemplateHaskellQuotes`, with a `LANGUAGE` pragma or for
the whole component.

```haskell
module Example (Point (..), double, pointFields, add) where

import Macrame (Expr, Macro, descOf)
import Macrame.Base (apply, asRecord, fieldNames)

double :: Macro (Expr -> Expr)
macro double x = x + x

data Point = Point {x :: Int, y :: Int}

-- ["x", "y"]
pointFields :: [String]
pointFields = expand fieldNames (expand asRecord (expand descOf Point))

-- pure (+) <*> a <*> b
add :: Maybe Int -> Maybe Int -> Maybe Int
add a b = expand apply (pure (+)) [a, b]
```

Another module uses `double` like this:

```haskell
module Use (four) where

import Example (double)

four :: Int
four = expand double 2
```

## Macros

Built in, from `Macrame`:

- `descOf :: Macro (Con -> DataDesc)`: the description of a type. The
  type must be a `data` or `newtype` declared in the source of the
  module being compiled, in ordinary syntax: no type parameters, no
  GADT syntax, no existentials or contexts, no operator constructors.
  An imported type is an error, and so is a type that a macro or a
  Template Haskell splice generates.

From `Macrame.Base` (package `macrame-base`):

- `apply :: Macro (Expr -> [Expr] -> Expr)`:
  `expand apply f [x1, ..., xn]` is `f <*> x1 <*> ... <*> xn`.
- `fieldNames :: Macro (RecordDesc -> Expr)`: the names of the fields
  of a record, as a list of strings.
- `asRecord :: Macro (DataDesc -> RecordDesc)`: turns what `descOf`
  gives into a `RecordDesc`. Only for a type with one record
  constructor of the same name. Write the type name unqualified:
  `expand descOf M.User` does not work with `asRecord`.

Shapes, from `Macrame.Shapes`:

- `data RecordDesc = Record Con [Field]`: a record, its name and its
  fields.
- `data FieldMeta = Optional`: a tag for a field, written
  `field :@ Optional :: Int`.

## Supported compilers

GHC 9.10.3, 9.12.2, 9.12.4 and 9.14.1. HLS is not supported. A use
typed at the GHCi prompt is not expanded.
