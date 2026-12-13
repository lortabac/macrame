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

expand deriveToJSON (expand asRecord (expand descOf User))
-- descOf gives the term
--   DataDesc User [RecCon User [userName :: Text, userAge :: Int]]
```

`deriveToJSON` is the consumer of section 9, which takes a
`RecordDesc`; `asRecord` is an ordinary macro that makes one from the
result of `descOf` (section 2 below).

The first version is small on purpose. It works on a type declared in
the module being compiled, in ordinary syntax and without type
parameters. What is left out is listed in section 8, and can be added
later.


## 2. The macro and its shape

`Macrame` exports both:

```haskell
descOf :: Macro (Con -> DataDesc)

data DataDesc = DataDesc Con [Constr]
```

- `DataDesc` holds the name of the type and its constructors, in the
  order of the declaration. `Constr` is the shape that `Macrame`
  already provides (section 3).
- `DataDesc` has one tag. A record and a sum are not told apart: a
  record is a type with one `RecCon`.
- The names `DataDesc` and `descOf` are provisional, like `Constr`.
- `descOf` is used like any macro, with `expand`. A module that uses
  it imports it from `Macrame`, and the import is marked as used,
  like that of any macro (section 11).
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

The result is a term, not text: a type such as `Maybe Int` stands in
it as a `Ty`, and the keyword `type` plays no part.

`DataDesc` has the same fields as the `SumDesc` of section 7. A
consumer that wants the `RecordDesc` of section 9 gets it with an
ordinary macro:

```haskell
asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon T fields]) = Record T fields
```

- `Record` assumes that the constructor has the name of the type. The
  repeated variable `T` tests that (section 5).
- The clause covers one length of the list and one tag, so the macro
  gets `IncompleteMacroClauses`, and a use on any other type is
  `NoMatchingMacroClause`.


## 3. Which declarations are accepted

`descOf` accepts a `data` or `newtype` declaration that:

- is written in the source of the module being compiled;
- is in ordinary syntax, not GADT syntax, with no type parameters;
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
- A use written in the type of a field, as in
  `data T = T (expand pair Int)`, is expanded first, as in an
  argument (section 4). Anything else in the type of a field is
  treated as in a type written in an argument (section 10 of
  SPEC.md).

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

- Only a name written in the module being compiled is resolved, and a
  built name (section 7), which belongs to the using module. A name
  written in any other module cannot be a type of this one, and is an
  error without being resolved (`NotLocalType`). This differs from
  ordinary names, which fall through to the using module when they
  are not in scope where they were written.
- The name is resolved as a type, at the top level of the module, by
  the plugin's resolver.
- It must be one type, declared in the source of the module.
- The answer is compared with GHC's after renaming, like every name
  the plugin resolves (`ResolutionMismatch`).

**Order.** The use and the declaration can come in any order, as for
any use (section 4):

```haskell
expand jsonFor Account          -- fine
data Account = Account { accountId :: Int }
```

Only a Template Haskell splice divides the module, as it does for GHC
(section 11): a use written before a top-level `$(…)` does not see a
type declared after it. GHC would reject the generated code there
anyway. A built name takes the segment of its outermost use.

This relies on one point that is still to settle. A use of a
declaration macro as a top-level line parses as a splice, and the
code cuts a segment there today. Once such a line is expanded, GHC
sees no splice, so the line must stop dividing the module, as the
plan of the resolver already says. Section 11 says that a name inside
such a line "belongs to the segment before the splice", which reads
the other way and has to be reworded. Tags are concerned in the same
way.

The name can reach `descOf` in several ways:

| The name is | Result |
|---|---|
| Written at the use, or in a clause of this module | Resolved in this module. |
| A head variable bound to a name written in this module | Resolved in this module. |
| A built name | Resolved in this module. |
| Written in another module: in a clause of it, or in an argument that one of its clauses passes | `NotLocalType`. |

The second row is the usual wrapper, defined in a library:

```haskell
jsonFor :: Macro (Con -> Decls)
macro jsonFor T = [d|
    expand deriveToJSON (expand asRecord (expand descOf T))
    expand deriveFromJSON (expand asRecord (expand descOf T))
  |]

expand jsonFor User       -- in the module that declares User
```

**The name in the result** is the argument itself, as it was written:
a qualified name stays qualified, and metadata on it stays.

**Where it works.** The outermost use that leads to `descOf` must be
written in the module that declares the type. A description built
with `descOf` can be named and reused in that module:

```haskell
user :: Macro DataDesc
macro user = expand descOf User
```

It cannot be shared with other modules. The body of `user` is
expanded at each use, so in another module `User` is a name written
elsewhere, and the use is an error. A description written by hand has
no such limit.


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
- `descOf` adds no metadata.
- There is no new rule for hygiene, capture or the origin of names.
  One consequence: a local variable around the use can capture a name
  of the result, as it can capture a name of a hand-written argument.
  In `f userName = expand g (expand descOf User)`, a reference to the
  field that `g` generates means the parameter. Nothing reports it:
  `MacroNameCaptured` is about names written in clauses.

The declaration is not changed, and nothing is generated by `descOf`
itself: its result is a term of a shape, which never reaches code.


## 6. Errors

Names and wording are provisional.

| Name | Condition |
|---|---|
| `UnknownType` | The argument of `descOf` is not a type in scope where it was written. If an expansion of the module defines a type of that name, the message says that the type is generated by a macro, and to use its description instead. |
| `AmbiguousType` | The argument refers to two different types where it was written. |
| `NotLocalType` | The argument is a type that the module being compiled imports, or a name written in another module. |
| `UnsupportedDeclaration` | The declaration is one that section 3 does not accept. The message names the feature. |

When each is reported depends on where the name is written:

| The name is | Reported |
|---|---|
| Written as the argument, at a use in the code of the module | At the use, before expansion. |
| Written as the argument, in a clause | When the defining module is compiled, even if the macro is never used, like every error that a definition decides (section 3). An imported type is `NotLocalType` there too: it can be local to no module that uses the macro. |
| The same clause, expanded in another module | `NotLocalType`, during expansion, with a chain. |
| A head variable or a built name | During expansion, with a chain. |

The plugin reports the first two errors itself. GHC never sees the
name, since the use is gone after expansion.

The refined message of `UnknownType` needs the top-level names that
the expansions of the module define. The plugin knows them once every
use is expanded, as for `GeneratedNameMismatch`, so this error is
found early and reported when the other uses are expanded. If the use
that would generate the type fails itself, or if a Template Haskell
splice generates the type, the plain message is given.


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
  mixes `PosCon` and `RecCon` needs a helper macro with one clause
  per tag.

Lifting the first limit is a feature of its own, not part of this
proposal.


## 8. Not in this version

Each of these can be added later. Only the third one touches
consumers that exist by then.

- **Metadata.** `descOf` adds none, and the user cannot add any per
  field. A later built-in could take it by name:
  `expand descWith User [userAge :@ Optional]`. The second parameter
  is a plain `[Var]`, matched by spelling against the fields of the
  type.
- **Imported types.** They need the types of the fields converted
  from GHC's compiled form back to syntax, and a rule for tests on a
  `Ty` that nobody wrote. An intermediate step is to store the text
  of the declaration in the macro table, so that a description is
  shared between modules compiled with the plugin.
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

- **Section 1**: the plugin resolves four kinds of name, not three,
  and "it cannot ask what any other name refers to" gets its
  exception. In the non-goals, "no reification of types" becomes: a
  macro can read a data declaration of the module being compiled,
  through `descOf`; there is still no access to the typechecker.
- **Section 2**: "a module that only uses macros needs no import"
  still holds for the sorts; a note says that `descOf` is imported.
- **Section 3**: `descOf` as a macro without clauses; `DataDesc` next
  to `Field` and `Constr`, where `Macrame` "provides two
  definitions"; "when errors are reported" gets the cases of
  section 6 above.
- **Section 9**: "a description is always written by hand" and "the
  specification fixes no shapes besides `Field` and `Constr`" no
  longer hold.
- **Section 11**: the type name as a fourth kind of name that the
  plugin resolves. The sentence about a name inside a use of a
  declaration macro as a top-level line is reworded: such a line does
  not divide the module (section 4 above).
- **Section 12**: the errors of section 6 above. They are reported
  with a chain in some cases and without one in others, which no
  table has today. The row of `UnknownMacro` says "a value without
  `macro` clauses", which `descOf` is.
- **Section 13**: "Inspecting declarations" is reworded, and the
  items of section 8 above are added.
- **Section 15.1**: the provisional names are no longer three.
- **Section 16**: `DataDesc` and `descOf` in the list of what
  `Macrame` exports.


## 10. Implementation notes

- **Reading the declaration.** A new reader turns a parsed data
  declaration into a term. The types of the fields are read like
  types written in an argument. The plugin already reads local
  declarations at parse time, for shapes, so the declarations are at
  hand.
- **Resolving.** The resolver is a pure function of the scopes of the
  module being compiled, so it can be called during expansion. Each
  identifier of a term already records the module where it was
  written, which is enough to tell a name of this module from any
  other.
- **Recognising `descOf`.** It is an ordinary exported value with a
  stub, so the lookup of an imported macro reads its signature as it
  does today. The plugin then recognises the entity and does not look
  for a table.
- **No new mechanism** for recompilation or for warnings. The import
  of `descOf` is marked as used like that of any macro, and the type
  is local, so there is no new dependency.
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
