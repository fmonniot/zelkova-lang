# Layout — the offside rule

Zelkova is indentation-sensitive: where a line starts decides which construct it belongs
to, and there are no braces to fall back on.

Two kinds of thing can go wrong with a line. The leading whitespace may be malformed in
its own right — an odd number of spaces, or a tab — in which case the error is about the
whitespace and says so. Or the whitespace may be well-formed and the *column* wrong for
the construct the line belongs to, in which case the error names the block that was
broken: "the branches of a `case … of`", "the expression of a `case … of`".

An error message may also name "the start of an indented block" or "the end of the block".
Those are not tokens you can write. They are Zelkova's block structure made explicit so that
a diagnostic has something to point at, and seeing one in a message means a layout rule was
violated rather than a token missed.

## Indentation is measured in two-space levels

Leading whitespace on a line must be an even number of spaces. One level is two spaces.

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

describe f =
  case f of
    On ->
      1

    Off ->
      0
```

An odd number of leading spaces is rejected before layout ever sees the line:

```zel expect=parse-error:IndentationError
module Example exposing (f)

f x =
   1
```

## A column is one character

A line's first character is in column 1, and each Unicode scalar value moves the column by one,
however many bytes it takes in the file and however wide it is drawn. The `é` below is one
column, so the two branches start on the same one:

```zel expect=parse-error:LayoutError
module Example exposing ()

type Flag
  = On
  | Off

f é = case é of On -> 1
                Off -> 0
```

**Known gap:** the block above should be accepted and is rejected, because the compiler counts a
column for each byte of the UTF-8 encoding and `é` is two.
[`docs/tickets/bug-70.md`](../tickets/bug-70.md) tracks it.

## Tabs are legal only inside a comment

A tab is an error anywhere in a source line except inside a comment. It does not matter
whether the tab is indenting the line, separating two tokens, or sitting alone on a line
that would otherwise be blank. Zelkova therefore takes no position on how wide a tab is,
because no position in a program can depend on one.

A tab in a line's leading whitespace:

```zel expect=parse-error:TabError
module Example exposing (f)

f x =
	1
```

A tab between two tokens, well after the line's first non-whitespace character, is the
same error:

```zel expect=parse-error:TabError
module Example exposing (f)

f x =
  1	+	2
```

So is a tab on a line that carries nothing else:

```zel expect=parse-error:TabError
module Example exposing (f)
	
f x =
  1
```

Inside a comment — from `--` to the end of the line, or between `{-` and `-}` — a tab is
ordinary text and is accepted:

```zel expect=ok
module Example exposing ()

-- a	tab in a line comment
{- and a	tab in a block comment -}
f x =
  1
```

## A blank line is blank whatever spaces it holds

A line holding only spaces is blank whatever its width: it neither breaks the even-width
rule nor closes any block.

The blank line in the example below is not empty: it holds three spaces, which would be an
odd-width indentation error on any line that had a token on it. Stripping that whitespace,
as an editor "cleaning" trailing whitespace will, turns the block into an example that
proves nothing.

```zel expect=ok
module Example exposing ()
   
f x =
  1
```

## A file starts at column 1

The first **token** of a source file is the `module` keyword, and it sits in column 1. A
comment on an earlier line may precede it — comments are consumed as part of the
indentation scan, so they are invisible to this rule:

```zel expect=ok
-- Comments before the header are fine.
module Example exposing ()

f x =
  1
```

Whitespace before `module` is not. A leading space is invalid under this rule; a leading
tab is invalid too, but as a tab (above).

```zel expect=parse-error:LayoutError
  module Example exposing (..)
```

The error reads "the first token of the file does not start in column 1" and points at
that token. The rule is about the token's column, so a block comment on the same line as
`module`, ahead of it, is refused too:

```zel expect=parse-error:LayoutError
{- header -} module Example exposing (..)
```

A file indented throughout gets the same error, on its first token:

```zel expect=parse-error:LayoutError
  module Example exposing (f)

  f x =
    1
```

## Top-level declarations

Every top-level declaration — `module`, `import`, a type declaration, a type annotation, a
function definition — begins in column 1. A token in column 1 on a line after the current
declaration started is what ends that declaration and begins the next; a declaration's own
continuation lines must therefore be indented.

```zel expect=ok
module Example exposing ()

first x =
  1

second x =
  2
```

A line written in column 1 where a continuation was meant closes the declaration, and the
parser is then handed the end of a declaration whose body never arrived.

```zel expect=parse-error:UnexpectedToken
module Example exposing (f)

f x =
1
```

A line indented past column 1 continues the declaration above it, however it was meant.
Written after a complete declaration, a line that begins a new one is rejected with an error
naming its indentation, whether it follows a module header:

```zel expect=parse-error:LayoutError
module Example exposing (f)

  f x =
    1
```

or a declaration whose last expression could take one more argument:

```zel expect=parse-error:LayoutError
module Example exposing (f, g)

f = 1

  g = 2
```

There is no separator between declarations. Blank lines between them are conventional and
carry no meaning.

A declaration written as several clauses is no exception. Each clause begins in column 1
and so ends the one before it; what makes them one declaration is that they share a name
and stand together, which is [Declarations](declarations.md#the-clauses-stand-together)'
rule rather than a layout one. See also
[Patterns](patterns.md#a-pattern-that-can-fail-and-one-that-cannot).

## `case … of`

### The scrutinee

The expression between `case` and `of` may span several lines. It opens a block of its
own, closed by the `of`:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

describe f =
  case
    f
  of
    On -> 1
    Off -> 0
```

### The first branch fixes the column for all of them

When the block of branches opens, the first token after it sets the column that every
branch in that block must start on. That column must be strictly deeper than the column of
the `case` keyword itself.

Branches may be written one per line:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

describe f =
  case f of
    On -> 1
    Off -> 0
```

A branch that starts **left** of the column the first branch established is an error:

```zel expect=parse-error:LayoutError
module Example exposing (describe)

type Flag
  = On
  | Off

describe f =
  case f of
      On -> 1
    Off -> 0
```

A branch that starts **right** of it is equally an error: a deeper line that begins a new
branch is a mistake, not a continuation of the branch above it:

```zel expect=parse-error:LayoutError
module Example exposing (describe)

type Flag
  = On
  | Off

describe f =
  case f of
    On -> 1
      Off -> 0
```

A deeper line begins a branch when it opens with a [pattern](patterns.md) followed by `->`.
Here the error is reported on `Off`, and names the column the branches start on.

A first branch on the line of the `of` fixes the column in the same way. Where that leaves an
odd number of spaces before the column, no line can be indented to it
([*Indentation is measured in two-space levels*](#indentation-is-measured-in-two-space-levels)),
so indentation cannot put a later branch there. One column right is already too far:

```zel expect=parse-error:LayoutError
module Example exposing ()

type Flag
  = On
  | Off

describe f = case f of On -> 1
                        Off -> 0
```

Even where a branch satisfies the enclosing block's own indentation, sitting level with
`case` — or left of it — is an error:

```zel expect=parse-error:LayoutError
module Example exposing (describe)

type Flag
  = On
  | Off

describe f =
  case f of
  On -> 1
  Off -> 0
```

A `case` written on the same line as the `=` that introduces the body puts the column its
branches must clear deep inside the line rather than at its start, so they have to follow it
there:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

describe f = case f of
              On -> 1
              Off -> 0
```

### A branch body is deeper than its pattern

A branch body may sit on the same line as its `->`, or on following lines indented past
the branch's own column. It may not start at the branch's column — that column belongs to
the next branch, so a body written there closes the branch and leaves it empty:

```zel expect=parse-error:UnexpectedToken
module Example exposing (describe)

type Flag
  = On
  | Off

describe f =
  case f of
    On ->
    1

    Off ->
      0
```

Written correctly, with the body one level deeper than the pattern:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

describe f =
  case f of
    On ->
      1

    Off ->
      0
```

### Nesting

A `case … of` in a branch body follows the same rules relative to its own position:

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
          1

        Off ->
          2

    Off ->
      0
```

### A closing bracket ends the `case` inside it

A `)`, `]`, `}` or `,` ends every `case` opened since the bracket it belongs to, wherever
the token stands on its line. A `case` in parentheses, in a tuple, in a list or in a record
field therefore needs no line break before the closing token:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

f g v =
  g (case v of
      On ->
        Off

      Off ->
        On)

h v =
  [ case v of
      On ->
        1

      Off ->
        2
  , 3
  ]
```

The branches of a `case` start deeper than the `case` keyword, which in a bracket is
further right than the line that opened it:

```zel expect=parse-error:LayoutError
module Example exposing (f)

type Flag
  = On
  | Off

f g v =
  g (case v of
    On ->
      Off)
```

A `,` ends only the `case` blocks opened inside the innermost bracket, so a tuple, list or
record in a branch body keeps its own commas:

```zel expect=ok
module Example exposing ()

type Flag
  = On
  | Off

f g v =
  g (case v of
      On ->
        (1, 2)

      Off ->
        (3, 4))
```

## `let … in`

### The bindings form a block

The bindings of a `let` form a block with the same column discipline as the branches of a
`case … of`: the first token after `let` fixes the column every binding starts on, a line
that starts on that column begins the next binding, and a line deeper than it continues the
binding above. The first binding may sit on the `let`'s own line; on a later line it must
be strictly deeper than the `let`. The column the first binding fixes is an ordinary
indentation, so it is subject to the two-space rule: [*Where `in` goes*](#where-in-goes)
has the consequence for a first binding beside the keyword.

```zel expect=ok
module Example exposing ()

f x =
  let
    y = x
    z = y
  in
  z
```

The same `let` with its first binding beside the keyword, which puts the column after
`let `:

```zel expect=ok
module Example exposing ()

f x =
  let y = x
      z = y
  in
  z
```

A binding may continue on deeper lines, and an annotation is a binding of its own on the
same column as the one it describes:

```zel expect=ok
module Example exposing ()

f : Int -> Int
f x =
  let
    double : Int -> Int
    double n =
      n
  in
  double x
```

A binding that starts **left** of the column the first one fixed is an error:

```zel expect=parse-error:LayoutError
module Example exposing ()

f x =
  let
      y = x
    z = y
  in
  z
```

So is a first binding on a later line that is not deeper than the `let`:

```zel expect=parse-error:LayoutError
module Example exposing ()

f x =
  let
  y = x
  in
  y
```

### Where `in` goes

`in` closes the block of bindings. It is written either on the line of its `let`, or first
on a line of its own, in a column right of the block the `let` is part of and no further
right than the `let` keyword. The block the `let` is part of is the top-level declaration,
the branch of a `case … of`, or the binding of another `let` that the `let` sits in; a line
that starts on that block's column, or left of it, would end the block instead. Leading
whitespace is an even number of spaces, so the columns an `in` can take are every other one,
and the `let`'s own column is not among them when the keyword stands on an odd number of
spaces, as it does after `ab n = `. The range is what keeps that `let` writable. The
expression after `in` may follow it on the same line or begin the next lines, at any column
the enclosing block allows, deeper than the `in` or not.

The whole `let` on one line:

```zel expect=ok
module Example exposing ()

f x = let y = x in y
```

`in` level with the `let`, which is where Elm's formatter puts it:

```zel expect=ok
module Example exposing ()

f x =
  let
    y = x
  in
  y
```

Left of the `let`, so long as it stays right of the declaration. Here the keyword follows
`ab n = `, which puts it on a column an `in` cannot have:

```zel expect=ok
module Example exposing ()

ab n = let
        x = n
      in
  x
```

The body may sit deeper than `in`:

```zel expect=ok
module Example exposing ()

f x =
  let
    y = x
  in
    y
```

In a branch of a `case … of` the block the `let` is part of is the branch, whose column is
its pattern's, so an `in` has to be right of the pattern:

```zel expect=ok
module Example exposing ()

f x =
  case x of
    _ ->
        let
          y = x
      in
      y
```

An `in` anywhere else is an error. It may not be deeper than its `let`:

```zel expect=parse-error:LayoutError
module Example exposing ()

f x =
  let
    y = x
    in
  y
```

It may not be at the end of the last binding's line, when that line is not the `let`'s:

```zel expect=parse-error:LayoutError
module Example exposing ()

f x =
  let
    y = x in
  y
```

And it may not be level with the block the `let` is part of, which here is the declaration:

```zel expect=parse-error:LayoutError
module Example exposing ()

f x =
  let
    y = x
in
  y
```

An `in` on the line of its `let` also ends a `case … of` still open in the last binding:

```zel expect=ok
module Example exposing ()

f n = let x = case n of _ -> 1 in x
```

A `let` whose first binding is beside the keyword puts every binding on the column after
`let `. That column has the parity of the keyword's, so when the keyword stands on an odd
number of spaces, a second binding on a line of its own is an odd number of spaces and is
rejected:

```zel expect=parse-error:IndentationError
module Example exposing ()

ab n = let x = n
           y = x
  in y
```

The first binding on a line of its own has a column of its own to choose, and is the way to
write such a `let` with more than one binding:

```zel expect=ok
module Example exposing ()

ab n = let
        x = n
        y = x
      in
  y
```
