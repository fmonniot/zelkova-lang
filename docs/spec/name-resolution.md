# Name resolution and scoping

Every name a program writes is resolved statically, from the text around it. Resolution asks
one question of each occurrence — *which declaration does it name?* — and there are only three
answers: exactly one, which is the ordinary case; none, which is an **unresolved** name; or
more than one, which is an **ambiguous** name. The last two are both errors: an unresolved name
has to be declared or imported, an ambiguous one has to be spelled so that it picks.

Nothing in the answer depends on a value, so a reader has exactly the information the compiler
does: the file, and the modules it imports.

## Namespaces

A program has six namespaces, and a name in one never collides with a name in another:

| Namespace | Holds | Written |
|---|---|---|
| values | top-level bindings, [class members](type-classes.md#declaring-a-class), parameters, pattern bindings | lowercase-initial |
| types | `type` declarations and [`class` declarations](type-classes.md#declaring-a-class) | uppercase-initial, in a [type expression](types.md#type-names), a [constraint](type-classes.md#constraining-an-annotation), or the head of a class or an instance |
| constructors | the variants of a `type` declaration | uppercase-initial, [in an expression](expressions.md#names) or a [pattern](patterns.md#constructor-patterns) |
| operators | `infix` declarations | operator characters, never letters |
| modules | the prefix of a qualified name | uppercase-initial, before the final `.` |
| labels | the fields of a [record type](records.md#the-type) | lowercase-initial, before a `:`, an `=` or after a `.` |

Which namespace an occurrence is looked up in is decided by how it is written and where it
sits, never by what happens to be in scope. So one spelling can be several unrelated things at
once, and each occurrence still has exactly one meaning:

```zel expect=ok
module Example exposing (Reading, Celsius, boiling)

type Reading
  = Celsius

type Celsius
  = Absolute

boiling : Reading
boiling =
  Celsius
```

`Celsius` is both a constructor of `Reading` and the name of a second type. The annotation
`boiling : Reading` names a type and the body `Celsius` names a constructor.

The one lowercase name that is not a value is a [type variable](#type-variables), which is not
resolved against a namespace at all: it is bound by the declaration it appears in.

A label is the one namespace with no declaration behind it. What puts a label in it is any
[record type](records.md#the-type) mentioning that label, so two record types may both carry `x`
without that being a clash, and which record a label belongs to is decided by the type it is read
against rather than by what is in scope. Nothing below therefore reaches a label: it is not
imported, not exposed, not shadowed, and never ambiguous.
[Records](records.md#labels-are-not-values) is the rest of it.

Module names are separate for the same reason. A module name is only ever read to the left of
a `.`, so a constructor named `Widget` and an imported module named `Widget` coexist:

```zel expect=ok package=prefix
module Widget exposing (Size, label)

type Size
  = Small

label : Size
label =
  Small
```

```zel expect=ok package=prefix
module Main exposing (Named, here, there)

import Widget

type Named
  = Widget

here : Named
here =
  Widget

there : Widget.Size
there =
  Widget.label
```

A [module name may contain dots](modules.md#the-module-header) and is still one name, so the
module part of a qualified name is everything before its **final** `.` and the local part is
what follows. `Ui.Widget.label` names `label` in `Ui.Widget`; there is no module `Ui` in it to
look anything up in.

## Scopes

A name is resolved in the scopes enclosing the place it is written, innermost first. There are
two kinds, and no more:

1. **A binding position** — a declaration's parameters, a [lambda](expressions.md#lambdas)'s
   parameter, a `case` branch's pattern, or the bindings of a
   [`let … in`](expressions.md#let--in). Each binds its names for the extent of
   one body — a `let` binds its own for its bindings and the expression after `in` — and these
   nest: a `case` inside a `case` branch is inside that branch's scope.
2. **The module's top level** — everything the module declares, plus every name its imports
   bring in unqualified.

There is no scope outside the module: a name is in scope because this module declares it or
imports it, and being declared in a neighbouring module — or in a dependency — is not being in
scope. The [default imports](modules.md#the-default-imports) are the one thing a module gets
without writing anything, and they are imports like any other, except that [a declaration may
replace a name only they supply](#a-top-level-name-comes-from-exactly-one-place).

An inner binding **shadows** an outer name of the same spelling — [Patterns](patterns.md#variable-patterns)
carries that rule and its consequences — and it applies to imported names exactly as it does to
a module's own declarations:

```zel expect=ok package=shadow
module Widget exposing (Size(..), label)

type Size
  = Small

label : Size
label =
  Small
```

```zel expect=ok package=shadow
module Main exposing (f)

import Widget exposing (Size(..), label)

f : Size -> Size
f label =
  case label of
    Small ->
      Widget.label
```

A `let` binding shadows a top-level name for the bindings of its `let` and the expression
after `in`, and nowhere else. Here the first element of the pair is the local `size`, and the
second is the top-level one again:

```zel expect=ok
module Example exposing (f)

type Size
  = Small
  | Large

size : Size
size =
  Small

f : (Size, Size)
f =
  (let size = Large in size, size)
```

A lambda's parameter shadows a top-level name in the lambda's body, and nowhere else. The
`size` after `->` is the parameter, which the annotation makes a `Colour`, and the one outside
the parentheses is the top-level `Size`:

```zel expect=ok
module Example exposing (f)

type Size
  = Small

type Colour
  = Red

size : Size
size =
  Small

f : (Colour -> Colour, Size)
f =
  ((\size -> size), size)
```

### A qualified name cannot be shadowed

`Widget.label` in that body still reaches the imported value, even though `label` alone means
the parameter. A binding position binds bare names — a pattern has no way to write a dotted
one — so nothing an inner scope does can change what a qualified name means. It is the fix for
a shadowed name and for an [ambiguous](#ambiguous-rather-than-unresolved) one, and it works
without knowing what else is in scope.

### A module has no prefix for itself

A qualifier names an import, and a module does not import itself. Inside `module Example`,
`Example.first` names nothing:

```zel expect=canonical-error:ModuleNotImported
module Example exposing (Size, first, second)

type Size
  = Small

first : Size
first =
  Small

second : Size
second =
  Example.first
```

A module's own declarations are in scope under their bare names throughout it, so the prefix
would say nothing the bare name does not — and reading it as "this module" would make one
prefix mean something different in every file it is written in.

Which prefix an import contributes is [Modules](modules.md#imports)' subject: the module's
name as written, or its alias, which **replaces** that name rather than adding to it.

## A top-level name comes from exactly one place

What a module declares and what it imports unqualified are one scope, not two, so a module that
declares `label` and also imports `label` unqualified is rejected. Neither shadows the other.
The fix is to pick one — drop the entry from the `exposing` list and write `Widget.label` where
the imported value is wanted, or rename the declaration.

```zel expect=ok package=clash
module Widget exposing (Size(..), label)

type Size
  = Small

label : Size
label =
  Small
```

```zel expect=canonical-error:DeclarationClashesWithImport package=clash
module Main exposing (x)

import Widget exposing (Size, label)

type Size
  = Big

label : Size
label =
  Big

x : Size
x =
  label
```

The error names the colliding name and labels the declaration beside the `exposing` entry
that imports it. The rule holds for `exposing (..)`, which collides the same way a named
entry does; the error labels the `import` line, there being no entry to point at. So a module
gaining an export can break a file that imports it openly.

```zel expect=canonical-error:DeclarationClashesWithImport package=clash
module Other exposing (y)

import Widget exposing (..)

label : Size
label =
  Small

y : Size
y =
  label
```

A name that only [the default imports](modules.md#the-default-imports) supply is replaced by a
declaration of it, as [a module's own `Int`](types.md#scalar-types) replaces the language's.

```zel expect=ok
module Example exposing (always)

always : Int -> Int
always n =
  n
```

A written import of one of the eight [replaces the implicit one](modules.md#the-default-imports)
and is an ordinary import for this rule: a declaration of a name it exposes is an error.

```zel expect=canonical-error:DeclarationClashesWithImport
module Example exposing (always)

import Basics exposing (..)

always : Int -> Int
always n =
  n
```

The rule holds in each namespace an import can put an unqualified name in: values, which
include a class member, types, which include a class, constructors and operators. A type and
a class share a namespace, so a declared type clashes with an imported class of its name and a
declared class with an imported type. A type constructor is brought in by the `T(..)` entry of
its type, so declaring a constructor of that spelling is an error even where the type's own
name is free. An operator has no qualified spelling, so only dropping the entry or renaming
the declaration resolves its clash.

```zel expect=ok package=clash-tables
module Widget exposing (Size(..), (+), Cls)

type Size
  = Small

add : Size -> Size -> Size
add a b =
  a

infix left 6 (+) = add

class Cls a where
  show : a -> a
```

```zel expect=canonical-error:DeclarationClashesWithImport package=clash-tables
module Constructor exposing (Mine(..))

import Widget exposing (Size(..))

type Mine
  = Small
```

```zel expect=canonical-error:DeclarationClashesWithImport package=clash-tables
module Operator exposing (Mine(..))

import Widget exposing ((+))

type Mine
  = Big

plus2 : Mine -> Mine -> Mine
plus2 a b =
  a

infix left 6 (+) = plus2
```

```zel expect=canonical-error:DeclarationClashesWithImport package=clash-tables
module Class exposing (Cls)

import Widget exposing (Cls)

class Cls a where
  display : a -> a
```

```zel expect=canonical-error:DeclarationClashesWithImport package=clash-tables
module TypeOverClass exposing (Cls(..))

import Widget exposing (Cls)

type Cls
  = Wrapped
```

```zel expect=canonical-error:DeclarationClashesWithImport package=clash-tables
module ClassOverType exposing (Size)

import Widget exposing (Size)

class Size a where
  display : a -> a
```

### A name is declared at most once

Within one module, each type is declared once and each operator carries [one `infix`
declaration](declarations.md#an-operator-has-one-infix-declaration): two declarations of one
name introduce two things with one name, and no rule chooses between them.

Repeated *value* bindings are not an exception. They are not two declarations but the
[clauses](declarations.md#clauses) of one, which is why they must agree on their parameter
count.

The second declaration of a name is the error:

```zel expect=canonical-error:TypeDeclaredTwice
module Example exposing (Size)

type Size
  = Small

type Size
  = Big
```

## Unresolved names

A name that no scope binds is an error where it is written, with the caret under the name
rather than under the declaration containing it. A bare name that nothing declares or imports:

```zel expect=canonical-error:VariableNotFound
module Example exposing (Size, x)

type Size
  = Small

x : Size
x =
  missing
```

A constructor is looked up in its own namespace, and an uppercase name that names no variant
fails the same way:

```zel expect=canonical-error:VariantNotFound
module Example exposing (Size, x)

type Size
  = Small

x : Size
x =
  Large
```

A qualified name resolves only if its prefix names an import *and* that module exposes the
name. A prefix that names no import is an error about the import, not about the name.

```zel expect=canonical-error:ModuleNotImported
module Example exposing (Size, x)

type Size
  = Small

x : Size
x =
  Widget.label
```

`Widget` below is compiled alongside `Main`, and `Main` still cannot see it:

```zel expect=ok package=notimported
module Widget exposing (Size, label)

type Size
  = Small

label : Size
label =
  Small
```

```zel expect=canonical-error:ModuleNotImported package=notimported
module Main exposing (Size, x)

type Size
  = Small

x : Size
x =
  Widget.label
```

The same holds for a qualified type: `Widget.Size` in a type annotation, where `Widget` is
not imported, is an error about the import.

```zel expect=canonical-error:ModuleNotImported package=notimported
module Typed exposing (f)

f : Widget.Size -> Int
f w =
  1
```

A prefix that does name an import, whose module exposes nothing of that name, is a missing
value, or for a qualified type a missing type (`W.Sizee` under `import Widget as W`):

```zel expect=ok package=missingmember
module Widget exposing (Size, label)

type Size
  = Small

label : Size
label =
  Small
```

```zel expect=canonical-error:VariableNotFound package=missingmember
module Main exposing (Size, x)
import Widget

type Size
  = Small

x : Size
x =
  Widget.lable
```

## Ambiguous rather than unresolved

A name brought into scope unqualified by two different imports is not an error at either
`import` line. It becomes one at each place the bare name is *written*, and only there. The
report names both candidates, and the qualified spelling of either is the fix.

```zel expect=ok package=ambiguous
module Widget exposing (Size(..), label, one, add, (+))

type Size
  = Small

label : Size
label =
  Small

one : Size
one =
  Small

add : Size -> Size -> Size
add a b =
  a

infix left 6 (+) = add
```

```zel expect=ok package=ambiguous
module Gadget exposing (Size(..), label, two, mul, (+))

type Size
  = Small

label : Size
label =
  Small

two : Size
two =
  Small

mul : Size -> Size -> Size
mul a b =
  a

infix left 6 (+) = mul
```

```zel expect=canonical-error:AmbiguousVariables package=ambiguous
module Main exposing (x)

import Widget exposing (label)
import Gadget exposing (label)

x : Widget.Size
x =
  label
```

The same rule holds in every namespace: two imports, one spelling, no reason to prefer either.
`Widget.Size` and `Widget.Small` are the fixes for a type and for a constructor.

```zel expect=canonical-error:AmbiguousTypes package=ambiguous
module Other exposing (y)

import Widget exposing (Size(..))
import Gadget exposing (Size(..))

y : Size
y =
  Small
```

The constructor is ambiguous where it is written as well, whatever the annotation says:

```zel expect=canonical-error:AmbiguousVariants package=ambiguous
module Spelled exposing (y)

import Widget exposing (Size(..))
import Gadget exposing (Size(..))

y : Widget.Size
y =
  Small
```

A class shares the types namespace, so two imports exposing one make it ambiguous wherever it
is written: in the context of an annotation, and as the head of an instance. The qualified
spelling of either is the fix.

```zel expect=ok package=ambiguous
module Loud exposing (Describe)

class Describe a where
  describe : a -> a
```

```zel expect=ok package=ambiguous
module Quiet exposing (Describe)

class Describe a where
  describe : a -> a
```

```zel expect=canonical-error:AmbiguousClasses package=ambiguous
module Fifth exposing (f)

import Loud exposing (Describe)
import Quiet exposing (Describe)

f : Describe a => a -> a
f x =
  x
```

An operator is the one case with no qualified spelling to fall back on —
[`Widget.(+)` is not writable](modules.md#operators) — so the fix there is an edit to an
`import` line: name what the file wants. Here both imports expose `+`, so `+` is ambiguous in
`z`.

```zel expect=canonical-error:AmbiguousOperators package=ambiguous
module Third exposing (z)

import Widget exposing (..)
import Gadget exposing (..)

z : Widget.Size
z =
  one + one
```

Narrowing the `Gadget` import to what the file uses from it leaves `Widget` the only module
exposing `+`, and `z` compiles:

```zel expect=ok package=ambiguous
module Fourth exposing (z)

import Widget exposing (..)
import Gadget exposing (two)

z : Widget.Size
z =
  one + one
```

### Order never decides

Once ambiguity is an error, nothing about resolution depends on the order things are written
in. [Declarations are unordered](declarations.md#declarations-are-unordered), and so are
imports: reordering either never changes what a name in the file means.

## Type variables

A [type variable](types.md#type-variables) is bound by the declaration it appears in, and by
nothing outside it. No lowercase spelling is privileged: `a`, `number` and `comparable` are the
same kind of name.

In an annotation, every lowercase name is a variable of that annotation. Two annotations that
happen to use the same letter share nothing:

```zel expect=ok
module Example exposing (Box, first, second)

type Box a
  = Box a

first : a -> a
first x =
  x

second : a -> Box a
second x =
  Box x
```

In a `type` declaration, the parameters between the type's name and the `=` are the binders,
and they are in scope throughout the variants. A variant may use those and no others: a
variable the declaration does not bind has no value to stand for, since there is no argument
position that would ever fix it.

A variable used anywhere in a variant's arguments counts, however deeply it is nested in a
function, a tuple, a record or another type's arguments. `Box` below binds nothing, so `a` has
no value to stand for:

```zel expect=canonical-error:VariantVariableUnbound
module Example exposing (Box)

type Box
  = Box a
```

The same holds for `a` inside a function type:

```zel expect=canonical-error:VariantVariableUnbound
module Example exposing (Box)

type Box
  = Box (a -> a)
```
