# Proposal: `descOf`, the description of an existing data type

**Status:** proposal, not part of SPEC.md yet. Nothing is implemented
and nothing here has been tried: the feasibility was judged by reading
SPEC.md and the current code. Section numbers refer to SPEC.md.


## 1. Summary

Today a description is always written by hand, as a `macro` clause
(section 9). A project that already has its data types must write each
of them a second time.

`descOf` is a built-in macro that takes the name of a data type and
gives its description:

```haskell
data User = User { userName :: Text, userAge :: Int }

expand deriveToJSON (expand descOf User)
-- descOf gives the term
--   DataDesc User [RecCon User [userName :: Text, userAge :: Int]]
```

The first version is small on purpose. It works on a type declared in
the module being compiled, in plain Haskell 98 form. What is left out
is listed in section 8, and can be added later without changing what
is described here.


## 2. The macro and its shape

`Macrame` exports both:

```haskell
descOf :: Macro (Con -> DataDesc)

data DataDesc = DataDesc Con [Constr]
```

- `DataDesc` holds the name of the type and its constructors, in the
  order of the declaration. `Constr` is the shape that `Macrame`
  already provides (section 3).
- There is one tag for every type. A record and a sum are not told
  apart: a record is a type with one `RecCon`.
- The names `DataDesc` and `descOf` are provisional, like `Constr`.
- `descOf` is used like any macro, with `expand`. A module that uses
  it imports it from `Macrame`.
- A use is checked like any use (section 4): one argument of sort
  `Con`, and a result of sort `DataDesc`. So a sort error is still
  reported before anything is expanded.
- `descOf` has no clauses. It is the one exception to "only a name
  with clauses is a macro" (section 3).

Examples:

```haskell
data Color = Red | Green | Blue
-- DataDesc Color [PosCon Red [], PosCon Green [], PosCon Blue []]

data Shape = Circle Double | Rect { width, height :: Double }
-- DataDesc Shape
--   [ PosCon Circle [Double]
--   , RecCon Rect [width :: Double, height :: Double] ]

newtype Age = Age Int
-- DataDesc Age [PosCon Age [Int]]

data Void
-- DataDesc Void []
```

`DataDesc` is the same shape as the `SumDesc` of section 7. A consumer
that wants the `RecordDesc` of section 9 gets it with an ordinary
macro:

```haskell
asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon _ fields]) = Record T fields
```

This macro has one clause, so it gets `IncompleteMacroClauses`, and a
use on a type that is not a single record is `NoMatchingMacroClause`.
It drops the name of the constructor: `Record` assumes that it is the
name of the type.


## 3. Which declarations are accepted

`descOf` accepts a `data` or `newtype` declaration that:

- is written in the source of the module being compiled;
- is in Haskell 98 form, with no type parameters;
- has only constructors named by identifiers, positional or record.

Details:

- Fields declared together, as `width, height :: Double`, are two
  fields.
- A constructor declared infix with an identifier, as in
  ``data P = Int `Pair` Int``, is a `PosCon`.
- A type with no constructors gives an empty list.
- These are accepted and ignored: strictness marks, `UNPACK` pragmas,
  `deriving` clauses and doc comments. A field `!Int` is described as
  `Int`.

Everything else is an error (section 6):

- type parameters;
- GADT syntax, existential variables, a context on a constructor or
  on the type;
- a constructor that is an operator;
- a name that is not a data declaration: a type synonym, a class, a
  type family, a data instance, a `type data` declaration;
- a type that the module imports;
- a type that the source of the module does not show: one that a
  macro or a Template Haskell splice generates.


## 4. Resolving the type name

The type name is a fourth kind of name that the plugin resolves
itself, after macro names, sorts and tags (section 11).

- It is resolved as a type, at the top level of the module where it
  was written, by the plugin's resolver, with the usual rule for
  segments between top-level splices.
- It must be one type, declared in the source of the module being
  compiled.
- The answer is compared with GHC's after renaming, like every name
  the plugin resolves (`ResolutionMismatch`).

The name can reach `descOf` in several ways:

| The name is | Resolved in | Result |
|---|---|---|
| Written at the use, or in a clause of this module | This module | Works. |
| A head variable bound to a name that the user wrote | The module where the user wrote it | Works when that is this module. |
| A literal name written in a clause of another module | That module | Error: not a type of this module. |
| A built name (section 7) | The using module | Works. |

The second row is the usual wrapper, defined in a library:

```haskell
jsonFor :: Macro (Con -> Decls)
macro jsonFor T = [d|
    expand deriveToJSON (expand descOf T)
    expand deriveFromJSON (expand descOf T)
  |]

expand jsonFor User       -- in the module that declares User
```

**When it is checked.** A name written as the argument is resolved
before expansion, like the name of a macro. A name that arrives
through a variable or a built name is known only during expansion, so
its errors are reported there, with an expansion chain.

**Where it works.** The outermost use that leads to `descOf` must be
written in the module that declares the type. A description built
with `descOf` can be named and reused in that module:

```haskell
user :: Macro DataDesc
macro user = expand descOf User
```

It cannot be shared with other modules. The body of `user` is
expanded at each use, so in another module `User` is an imported
type, and the use is an error. A description written by hand has no
such limit.


## 5. What the result means

The description is the term that the user would get by writing it by
hand as an argument, at the place where the type name was written.

- The names of the constructors and of the fields, and the types of
  the fields, are those of the declaration. They are identifiers of
  this module, and GHC resolves them with the rest of the module.
- Two names are identical by the rule of section 5: same spelling,
  same module. A field name of the result is identical to the same
  name written by the user in this module.
- The types of the fields are the types as the declaration writes
  them, so a test on a `Ty` compares names as written, as everywhere.
- The result carries no metadata.
- There is no new rule for hygiene, capture or the origin of names.

The declaration is not changed, and nothing is generated by `descOf`
itself: its result is a term of a shape, which never reaches code.


## 6. Errors

Names and wording are provisional.

| Name | Condition |
|---|---|
| `UnknownType` | The argument of `descOf` is not a type in scope where it was written. If an expansion of the module defines a type of that name, the message says that the type is generated by a macro, and to use its description instead. |
| `AmbiguousType` | The argument refers to two different types where it was written. |
| `NotLocalType` | The argument is a type that the module being compiled does not declare. |
| `UnsupportedDeclaration` | The declaration is one that section 3 does not accept. The message names the feature. |

All four are reported at the use: before expansion for a name written
as the argument, and during expansion, with a chain, otherwise.

The plugin reports the first two itself. GHC never sees the name,
since the use is gone after expansion.

The refined message of `UnknownType` needs the top-level names that
the expansions of the module define. The plugin knows them once every
use is expanded, as for `GeneratedNameMismatch`. For a type that a
Template Haskell splice generates it cannot know, and the plain
message is given.


## 7. Limits that are not new

`descOf` does not change what a consumer can generate. Two limits of
section 13 matter more with it, because the form of the description
is no longer chosen by its author:

- **Positional fields cannot be bound.** No macro can generate
  `f (Circle r) = …`: that needs one fresh variable per field and a
  `spread` in a pattern. A consumer can declare, rebuild and
  construct a positional constructor, and cannot read its fields.
  Records are read with their selectors, and enums need no fields.
- **No choice per element in a loop.** A list of constructors that
  mixes `PosCon` and `RecCon` is taken apart by a recursive macro.

Lifting the first limit is a feature of its own, not part of this
proposal.


## 8. Not in this version

Each of these can be added later without changing the rest.

- **Metadata.** The result carries none, and the user cannot add any
  per field. A later built-in could take it by name:
  `expand descWith User [userAge :@ Optional]`. The second parameter
  is a plain `[Var]`, matched by spelling against the fields of the
  type.
- **Imported types.** They need the types of the fields converted
  from GHC's Core back to syntax, and a rule for tests on a `Ty` that
  nobody wrote. An intermediate step is to store the text of the
  declaration in the macro table, so that a description is shared
  between modules compiled with the plugin.
- **Type parameters.** They can come as a second tag of `DataDesc`.
  The consumers that exist by then get `IncompleteMacroClauses`, and
  a use on a parameterised type is `NoMatchingMacroClause`, not wrong
  code.
- **Strictness**, as metadata that `descOf` adds to a field.
- **`Optional` and `Maybe`.** In section 9 a description says
  `userAge :@ Optional :: Int`, and the consumers declare
  `Maybe Int`. `descOf` gives the declared type, `Maybe Int`, with no
  tag. A library macro can turn one convention into the other; the
  language does nothing about it.


## 9. Changes to SPEC.md

- **Section 1**, non-goals: "no reification of types" becomes: a
  macro can read a data declaration of the module being compiled,
  through `descOf`; there is still no access to the typechecker.
- **Section 3**: `descOf` as a macro without clauses; `DataDesc` next
  to `Field` and `Constr`.
- **Section 9**: "a description is always written by hand" no longer
  holds.
- **Section 11**: the type name as a fourth kind of name that the
  plugin resolves.
- **Section 12**: the errors of section 6 above.
- **Section 13**: "Inspecting declarations" is reworded, and the
  items of section 8 above are added.
- **Section 16**: `DataDesc` and `descOf` in the list of what
  `Macrame` exports.


## 10. Implementation notes

- **Reading the declaration.** A new reader turns a parsed data
  declaration into a term. The types of the fields are copied as
  syntax. The plugin already reads local declarations at parse time,
  for shapes, so the declarations are at hand.
- **Resolving.** The resolver is a pure function of the scopes of the
  module, so it can be called during expansion. Each identifier of a
  term already records the module where it was written.
- **Recognising `descOf`.** It is an ordinary exported value with a
  stub, so the lookup of an imported macro reads its signature as it
  does today. The plugin then recognises the entity and does not look
  for a table.
- **No new mechanism** for recompilation or for unused imports:
  nothing is imported.
- **Order of work.** After declaration macros, since the useful
  consumers produce declarations, and after macro tables, since the
  consumers come from other modules. The refined message of
  `UnknownType` can follow with `GeneratedNameMismatch`.

Open points, left to the specification or the implementation:

- whether `descOf` can be passed by name, for a parameter of sort
  `Macro (Con -> DataDesc)`;
- the source location that the names of the result carry: that of the
  declaration, or that of the type name at the use;
- the names `descOf`, `DataDesc` and those of the errors, and the
  wording of the messages.
