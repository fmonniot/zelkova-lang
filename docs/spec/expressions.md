# Expressions

An expression denotes a value. Every declaration's body is one, every argument to a function
is one, and every branch of a `case` is one — there is no statement form anywhere in the
language.

## The forms

| Form | Written |
|---|---|
| Literal | `42`, `1.5`, `'x'`, `"hello"` |
| Variable | `count`, `List.map` |
| Constructor | `Nothing`, `Maybe.Just` |
| Application | `f x y` |
| Operator application | `a + b` |
| Prefix negation | `-x` |
| Grouping | `(a)` |
| Tuple | `(a, b)`, `(a, b, c)` |
| Conditional | `if c then a else b` |
| Case analysis | `case v of …` |
| Local bindings | `let … in …` |
| Lambda | `\x -> e` |

Three more forms — list literals, records, and record field access — are part of the language
and are specified in their own chapters: [Lists](lists.md) for the first and
[Records](records.md) for the other two, and [Forms specified in other
chapters](#forms-specified-in-other-chapters) at the foot of this chapter lists them.

## Literals

A literal is an expression whose value is written out in full. The spelling of each is
[Lexical structure](lexical-structure.md#literals)' subject.

### A literal's type is its spelling

**A numeric literal written without a point is an `Int`. One written with a point is a
`Float`.**

```zel expect=ok
module Example exposing ()

count = 1

ratio = 1.5

letter = 'x'
```

An annotation cannot change that: a declaration annotated `Float` whose body is `1` is an
error, and the fix is to write `1.0`. Arithmetic between the two is an error for the same
reason.

```zel expect=type-error
module Example exposing (ratio)

ratio : Float
ratio = 1
```

Because a literal carries no constraint, nothing in the language defaults: there is no fallback
rule, and no class the compiler has to know by name.

The cost lands in one place: inside a function constrained over a numeric class, a literal is
already concrete, so it cannot be used at the constrained type:

```zel expect=type-error:RigidVariable
module Example exposing (double)

double : Number a => a -> a
double x =
  mul x 2
```

`2` is an `Int`, so `mul x 2` would make `a` an `Int`, and the annotation promises every `a`
that has a `Number` instance. `double x = add x x` is the way to write it, and a class that
wants numeric constants declares them as members.

### There is no boolean literal

`Bool` is an ordinary union type and `True` and `False` are its constructors, resolved and
shadowed like any other name — see [Reserved words](lexical-structure.md#reserved-words).

### String literals

A string literal is an expression of type `String`; see
[Lexical structure](lexical-structure.md#strings) for what it may contain.

```zel expect=ok
module Example exposing ()

greeting = "hello"
```

## Names

A **variable** is a lowercase-initial name, optionally qualified by a module. A
**constructor** is an uppercase-initial one, likewise qualifiable. Which module a name is
looked up in, and what makes one ambiguous, is
[Name resolution and scoping](name-resolution.md)' subject.

```zel expect=ok
module Example exposing ()

type Shape
  = Square
  | Circle

area shape =
  shape

corners = Square
```

A constructor is an ordinary function of its arguments, so it applies and partially applies
like one:

```zel expect=ok
module Example exposing ()

type Box a
  = Box a

boxed = Box 1

wrap = Box
```

`wrap` here is the constructor itself, not applied to anything — a function from `a` to
`Box a`.

## Application

A function is applied to an argument by writing them next to each other. Application is
**left-associative**, so `f x y` is `(f x) y`: `f` is applied to `x`, and the result is
applied to `y`. Every function takes exactly one argument and a multi-argument function is one
that returns a function, which is why partial application needs no syntax of its own.

```zel expect=ok
module Example exposing ()

apply f x =
  f x

twice f x =
  f (f x)
```

**Application binds tighter than every other form.** An argument is therefore an *atomic*
expression — a literal, a name, a parenthesised expression, or a tuple — and anything else has
to be parenthesised. `f (f x)` above needs its parentheses: `f f x` would be `(f f) x`.

The same rule is why `if` and `case` need parentheses in argument position. `g if c then a
else b` cannot be read as applying `g` to a conditional, because `g` claims `if` as its
argument before the conditional is assembled, and `if` is not an atomic expression:

```zel expect=parse-error:UnexpectedToken
module Example exposing (Flag, f)

type Flag
  = On
  | Off

f g c = g if c then On else Off
```

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

f g c = g (if c then On else Off)
```

Nothing in the grammar restricts what may be applied. Applying a value that is not a function
is a type error rather than a syntax error:

```zel expect=type-error:UnificationFailed
module Example exposing ()

f = 1 2
```

## Grouping and tuples

Parentheses around a single expression **group**: `(a)` is `a`, and no node exists for the
parentheses. Parentheses around two or three comma-separated expressions build a **tuple**.

```zel expect=ok
module Example exposing ()

pair a b = (a, b)

triple a b c = (a, b, c)

nested a b = ((a, b), b)
```

A tuple has two or three elements only — see [Tuple types](types.md#tuple-types), which
carries the reasoning. Four elements is a *syntax* error:

```zel expect=parse-error:UnexpectedToken
module Example exposing (f)

f a b = (a, b, a, b)
```

## Operators

### An operator is a name

An operator has no meaning of its own. It is a name, bound by an
[`infix` declaration](lexical-structure.md#operators) to an ordinary function, and `a + b` is
that function applied to `a` and `b`. Nothing about arithmetic, comparison or composition is
built into the language: `std/core` declares every operator it offers in exactly the way a
program declares its own.

```zel expect=ok
module Example exposing ()

infix left 6 (+) = add

add : a -> b -> a
add a b =
  a

sum a b c =
  a + b + c
```

An operator with no `infix` declaration in scope is an unresolved name, and the diagnostic
says so under the operator itself:

```zel expect=canonical-error:VariableNotFound
module Example exposing (f)

f a b =
  a + b
```

### Naming an operator

An operator wrapped in parentheses is an expression denoting the function it is bound to. It
is the same spelling an `infix` declaration and an [`exposing`](modules.md) list use, so a
module that exports `(+)` exports something an expression can name.

```zel expect=ok
module Example exposing ((+), add, plus)

infix left 6 (+) = add

add : Int -> Int -> Int
add a b =
  a

plus : Int -> Int -> Int
plus = (+)
```

`(-)` names the function `-` is bound to, and `(-x)` is the [negation](#prefix-negation) of `x`
in parentheses.

### Precedence and associativity

Each `infix` declaration gives its operator a **precedence** and an **associativity**, and
those two decide how an expression holding more than one operator groups. A higher precedence
binds tighter, so `a * b + c` is `(a * b) + c` when `*` is declared above `+`. Among operators
of equal precedence, `left` groups leftward and `right` groups rightward: `a - b - c` is
`(a - b) - c`, and `a ++ b ++ c` is `a ++ (b ++ c)`.

Grouping is decided by these declarations alone. It does not depend on spacing, on the order
the declarations appear in, or on anything the operators are bound to.

```zel expect=ok
module Example exposing ()

infix left 6 (+) = add

infix left 7 (*) = mul

add : a -> b -> a
add a b =
  a

mul : a -> b -> a
mul a b =
  a

poly a b c =
  a * b + c
```

### Equal precedence, disagreeing associativity

Two operators of the same precedence group an expression only when they agree how — both
`left` or both `right`. Anything else has no unambiguous grouping, and an expression that
mixes the two without parentheses is rejected. A `left` against a `right` disagrees. An
operator declared `non` agrees with nothing at all, itself included:

```zel expect=canonical-error:AmbiguousOperatorPrecedence
module Example exposing ((==), eq, chain)

infix non 4 (==) = eq

eq : a -> b -> a
eq a b =
  a

chain a b c =
  a == b == c
```

Falling back to left-grouping would let `a == b == c` compile as `(a == b) == c`, comparing a
boolean against `c`.

Two *different* `non` operators of the same precedence are rejected for the same reason. They
do not disagree — neither offers to group the other — and there is no grouping left to fall
back on:

```zel expect=canonical-error:AmbiguousOperatorPrecedence
module Example exposing ((<), (>), lt, gt, chain)

infix non 4 (<) = lt

infix non 4 (>) = gt

lt : a -> b -> a
lt a b =
  a

gt : a -> b -> a
gt a b =
  a

chain a b c =
  a < b > c
```

### Prefix negation

A `-` with no left operand available is **prefix negation** rather than subtraction. That rule
has no exceptions: it reads off the text alone and never off the spacing.

At the start of an expression there is no left operand, so `-` negates:

```zel expect=ok
module Example exposing ()

opposite : Int -> Int
opposite n =
  -n
```

Directly after a binary operator there is no left operand either, so `-` negates there too,
and `a - -b` is `a` minus the negation of `b`:

```zel expect=ok
module Example exposing ()

infix left 6 (-) = sub

infix left 6 (+) = add

sub : a -> b -> a
sub a b =
  a

add : a -> b -> a
add a b =
  a

f : Int -> Int -> Int
f a b =
  a - -b
```

After an expression there *is* a left operand, so `-` is subtraction — including in what looks
like argument position. `g -n` is `g - n`, not `g` applied to the negation of `n`:

```zel expect=ok
module Example exposing ()

infix left 6 (-) = sub

sub : a -> b -> a
sub a b =
  a

f g n =
  g -n
```

Reading `g -n` as an application would make meaning turn on spacing alone. Write `g (-n)` when
an argument is what is meant.

Negation takes exactly the operand in front of it, and binds tighter than every operator
however that operator is declared. `-a + b` is `(-a) + b` and `-a * b` is `(-a) * b`; a
negation that is meant to cover more is written with parentheses, as `-(a + b)`.

```zel expect=ok
module Example exposing ()

infix left 6 (-) = sub

infix left 6 (+) = add

sub : a -> b -> a
sub a b =
  a

add : a -> b -> a
add a b =
  a

f : Int -> Int -> Int
f a b =
  -a + b
```

That block pins the syntax only — both groupings type the same, and nothing here evaluates
anything. `crates/zelkova-compiler/tests/canonical.rs` is where the grouping itself is pinned.

There is likewise no negative literal: `-1` is negation applied to the literal `1`. A
[pattern](patterns.md#literal-patterns) carries its sign on the literal instead, because
pattern syntax is closed and never looks an operator up.

`-e` is `negate e`, with the `negate` that `Basics` declares as a member of
[`Number`](type-classes.md#what-the-standard-library-declares), whatever the module has in scope. A
declaration, a parameter or a `let` binding named `negate` does not capture it:

```zel expect=ok
module Example exposing (opposite)

negate : Bool -> Bool
negate b =
  b

opposite : Int -> Int
opposite n =
  -n
```

An import of `Basics` under an alias, or one that exposes no `negate`, leaves `-e` with the
same meaning:

```zel expect=ok
module Example exposing (opposite)

import Basics as B

opposite : B.Int -> B.Int
opposite n =
  -n
```

## `if … then … else`

`if c then a else b` evaluates `c`, which must be a `Bool`, and has the value of `a` or of
`b`. **The `else` is not optional** — an `if` with no value for one of its cases could not be
an expression.

```zel expect=parse-error:UnexpectedToken
module Example exposing (Flag, f)

type Flag
  = On
  | Off

f c = if c then On
```

Both arms are ordinary expressions, so an `else if` chain is nesting rather than a form of its
own:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

classify a b =
  if a then
    On
  else if b then
    Off
  else
    On
```

An `if` may appear wherever an expression may, subject to the
[application](#application) rule above: parenthesised in argument position, bare elsewhere.

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

f c = (if c then On else Off, Off)

g c =
  case if c then On else Off of
    On ->
      Off

    Off ->
      On
```

An `if` extends rightward as far as it can. Used as an operator's right operand it swallows
everything after it, so `1 + if c then a else b` is `1 + (if c then a else b)`; by the same
rule, an `if` on the *left* of an operator swallows the operator too. `if c then 1 else 2 + 3`
is `if c then 1 else (2 + 3)`, so parentheses are the only way to make an `if` a left operand.

```zel expect=ok
module Example exposing ()

infix left 6 (+) = add

add : a -> b -> a
add a b =
  a

f c =
  1 + if c then 2 else 3
```

## `case … of`

`case v of` matches `v` against a list of branches, each a pattern, `->`, and an expression.
The branches are tried in the order written and the first match wins; between them they must
cover the type of `v`. Every branch has the same type, which is the type of the whole
expression.

What a pattern may be, and what binding one means, is [Patterns](patterns.md)' subject. Where
the branches must sit on the page is [Layout](layout.md#case--of)'s.

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

invert flag =
  case flag of
    On ->
      Off

    Off ->
      On
```

A `case` has **at least one branch**. A `case` with none could not have a value:

```zel expect=parse-error:UnexpectedToken
module Example exposing (f)

f v =
  case v of
```

A `case` is an expression like any other, so it nests in both positions — as the scrutinee of
another `case`, and as a branch body:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

both a b =
  case a of
    On ->
      case b of
        On ->
          On

        Off ->
          Off

    Off ->
      Off
```

A `case` may be parenthesised, so it may also appear as an argument, a tuple element, an
operand, or the scrutinee of another `case`:

```zel expect=ok
module Example exposing (Flag, f)

type Flag
  = On
  | Off

f : (Flag -> Flag) -> Flag -> Flag
f g v =
  g (case v of
      On ->
        Off

      Off ->
        On)
```

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

infix left 6 (+) = add

add : a -> b -> a
add a b =
  a

pair v =
  (case v of
    On ->
      1

    Off ->
      2, 3)

sum v =
  (case v of
    On ->
      1

    Off ->
      2) + 4

nested v w =
  case (case v of
          On ->
            w

          Off ->
            On) of
    On ->
      1

    Off ->
      2
```

Where a bracketed `case` ends on the page is [Layout](layout.md#a-closing-bracket-ends-the-case-inside-it)'s.

A `case` may be the last right operand of an operator, with its branches indented past the
line the operator ends. The last branch's body extends as far to the right as any branch
body does, so `3 + 4` is the whole of the last branch's body here:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

infix left 6 (+) = add

add : a -> b -> a
add a b =
  a

f v =
  1 +
    case v of
      On ->
        2

      Off ->
        3 + 4
```

A `case` in the `then` arm of an `if` ends where the `else` begins, the same as any other
block that a following keyword closes:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

f c v =
  if c then
    case v of
      On ->
        Off

      Off ->
        On
  else
    On
```

## `let … in`

`let bindings in expression` introduces names visible in the bindings themselves and in the
expression after `in`. The value of the whole is the value of that expression. Where the
bindings and the `in` sit on the page is [Layout](layout.md#let--in)'s subject.

```zel expect=ok
module Example exposing (f)

bounds : Int -> (Int, Int)
bounds n =
  (n, n)

f : Int -> Int
f n =
  let
    double x =
      mul 2 x

    (lo, hi) =
      bounds n
  in
  double (add lo hi)
```

A `let` binding takes any form a module's declarations take — a
[type annotation](types.md#type-annotations), a value binding, and a function binding with
parameters — and one more, a [destructuring pattern](patterns.md#where-a-pattern-may-appear)
on the left of the `=`. Two bindings of one name that stand together are clauses of one
binding, read as a [declaration's clauses](declarations.md#the-clauses-stand-together) are.
Apart from that, no name is bound twice by one `let`, whether by two patterns or by a pattern
and a binding:

```zel expect=canonical-error:LetNameRepeated
module Example exposing ()

f n =
  let
    x = n
    (x, y) = (n, n)
  in
  x
```

Two clauses of one binding with another binding between them stand apart, and a clause that
stands apart is an error:

```zel expect=canonical-error:ClauseStandsApart
module Example exposing ()

type Flag
  = On
  | Off

f : Int -> Int
f n =
  let
    g On = Off
    z = 2
    g Off = On
  in
  z
```

An annotation between them, the binding's own included, makes them apart too:

```zel expect=canonical-error:ClauseStandsApart
module Example exposing ()

type Flag
  = On
  | Off

f : Int -> Int
f n =
  let
    g On = Off
    g : Flag -> Flag
    g Off = On
  in
  n
```

An annotation describes the binding of its name, and
[goes where a declaration's does](types.md#where-an-annotation-goes): on the line directly above
the binding, on the same column, with nothing between the two, not another binding, a comment or
a blank line. A `let` binding carries at most one.

**Known gap:** an annotation that stands apart from its binding is accepted
([`LANG-101`](../tickets/lang-101.md)):

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

f : Flag -> Flag
f n =
  let
    x : Flag

    -- another binding, between the two
    y = On

    x = n
  in
  x
```

A variable a destructuring pattern binds has no binding of its own for an annotation to
describe, and annotating one is an error:

```zel expect=canonical-error:LetAnnotationOfPatternVariable
module Example exposing ()

f p =
  let
    x : Int
    (x, y) = p
  in
  x
```

A destructuring pattern must be
[irrefutable](patterns.md#a-pattern-that-can-fail-and-one-that-cannot), since there is
nowhere for a failed match to go:

```zel expect=canonical-error:RefutableLetPattern
module Example exposing ()

type Maybe a
  = Just a
  | Nothing

f n =
  let
    ((Just a), b) = (Just n, n)
  in
  b
```

The bindings of one `let` are **mutually recursive**: every one of them is in scope in every
other's body, and in the expression after `in`, so the order they are written in does not
matter and two functions may call each other.

```zel expect=ok
module Example exposing ()

type Parity
  = Even
  | Odd

f n =
  let
    even x =
      odd x

    odd x =
      case x of
        Even -> Even
        Odd -> even Even
  in
  even n
```

A value with no parameters is evaluated once, before the expression that uses it, so one that
depends on itself, directly or through the other bindings, has nothing to start from and is an
error, as it is at the top level:

```zel expect=canonical-error:SelfDependency
module Example exposing ()

f n =
  let
    a = b
    b = a
  in
  a
```

A `let` binds nothing outside itself. It is the only construct that introduces a name that is
not a declaration or a pattern, and the name is out of scope once the expression after `in`
ends:

```zel expect=canonical-error:VariableNotFound
module Example exposing ()

f n =
  (let y = n in y, y)
```

A `let` may appear wherever an `if` may: parenthesised in argument position and as the operand of
a [prefix negation](#prefix-negation), bare elsewhere. It extends rightward as far as it can. Used as an operator's right operand it
swallows everything after it, so `1 + let y = 2 in y + 3` is `1 + (let y = 2 in (y + 3))`.

```zel expect=ok
module Example exposing ()

infix left 6 (+) = add

add : Int -> Int -> Int
add a b =
  a

f =
  1 + let y = 2 in y + 3
```

As the operand of a prefix negation it needs its parentheses, so this is an error:

```zel expect=parse-error:UnexpectedToken
module Example exposing ()

infix left 6 (+) = add

add : Int -> Int -> Int
add a b =
  a

f =
  1 + -let y = 2 in y
```

A binding written without an annotation is as general as its body allows, so one function a
`let` binds may be used at two types in the same expression. A binding's type is never more
general than the names it uses from outside the `let`: a binding that uses a parameter of the
enclosing function has that parameter's type, whatever it turns out to be. Nor does a binding
gain a constraint: a type variable a [class](type-classes.md) constrains is decided by the
binding's uses, not left open.

```zel expect=ok
module Example exposing ()

f : Int -> Bool -> (Int, Bool)
f n b =
  let
    same x =
      x
  in
  (same n, same b)
```

A binding with an annotation has exactly the annotation's type, and a body that contradicts it
is an error:

```zel expect=type-error:UnificationFailed
module Example exposing ()

f : Int -> Bool -> Int
f n b =
  let
    y : Int
    y = b
  in
  y
```

A type variable in a `let` binding's annotation is the enclosing annotation's variable of that
name when there is one: the annotation of the declaration the `let` is written in, or of a `let`
binding around it. A name no enclosing annotation writes is a variable of the binding's own, and
the binding must work for every choice of it. An instance's head is not an annotation, so a
variable it writes is not one a `let` inside the instance can name. So in a declaration annotated `f : a -> a`, a
binding annotated `y : a` has the type of `f`'s argument.

A context on a `let` binding's annotation is an error; whether one should be allowed is
[an open question](#open-questions).

**Known gap:** an annotation on a `let` binding that names a type variable is rejected
([`LANG-92`](../tickets/lang-92.md)):

```zel expect=canonical-error:LetAnnotationVariable
module Example exposing ()

f n =
  let
    same : a -> a
    same x =
      x
  in
  same n
```

## Lambdas

`\patterns -> expression` is an anonymous function. It takes one or more parameters, and
`\x y -> e` means the same as `\x -> \y -> e`, matching the way
[application](#application) and the [function arrow](types.md#the-function-arrow) already
associate.

```zel expect=ok
module Example exposing (Flag, first)

type Flag
  = On
  | Off

first : Flag -> Flag -> Flag
first =
  \x y -> x
```

Each parameter is a [binding position](name-resolution.md#scopes) of its own, visible in the
parameters' one body. The parameters of `\x x -> x` are two bindings, and the body names the
second.

A parameter is a pattern, [parenthesised as an argument
is](patterns.md#where-a-pattern-is-parenthesised). A lambda has one body, so a pattern that can
fail has nowhere to fall through to: only
[irrefutable patterns](patterns.md#a-pattern-that-can-fail-and-one-that-cannot) may appear.

```zel expect=ok
module Example exposing (Point, first)

type Point a
  = Point a a

first : Point a -> a
first =
  \(Point x y) -> x
```

```zel expect=canonical-error:RefutableLambdaPattern
module Example exposing (Maybe, get)

type Maybe a
  = Just a
  | Nothing

get : Maybe a -> a
get =
  \(Just x) -> x
```

A lambda's body extends as far to the right as it can, so `\x -> f x y` is `\x -> (f x y)` and
a lambda used as an argument is parenthesised like any other non-atomic expression. A lambda
cannot span multiple lines: everything from its `\` to the end of its body is on one line.

```zel expect=parse-error:LayoutError
module Example exposing (identity)

identity : a -> a
identity =
  \x ->
    x
```

## Forms specified in other chapters

Three expression forms are part of the language and are specified elsewhere:

| Form | Where it is specified |
|---|---|
| List literals — `[1, 2]` | [Lists](lists.md#list-literals) |
| Records — `{ a = 1 }`, `{ r \| a = 2 }` | [Records](records.md#building-a-record) |
| Field access — `r.name`, `.name` | [Records](records.md#reading-a-field) |

```zel expect=ok
module Example exposing (f)

f : { name : Int } -> Int
f r =
  r.name
```

## Open questions

- **Whether a `let` binding's annotation may carry a context.** `same : Eq a => a -> a`, written
  inside a declaration, would be a constrained function that is local to it. Whether the language
  has those is unsettled.
