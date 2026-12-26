# Lexical structure

A Zelkova source file is read in three stages. A **tokenizer** turns characters into tokens;
a **layout** pass inserts block markers by looking at where each line starts
([Layout](layout.md)); a **grammar** assembles tokens into declarations. This chapter is the
first stage: what the characters of a file mean, before any structure is imposed on them.

Zelkova takes its surface syntax from Elm. Every rule below is stated here in full.

## Source text

A source file is Unicode text, encoded as UTF-8, in a file whose name ends in `.zel`.

A line ends at a line feed (`U+000A`). A carriage return immediately followed by a line feed
(`U+000D U+000A`) is one line ending and means exactly the same thing, so a file written on
Windows and the same file written on Unix tokenize identically. A carriage return anywhere
else is not valid source text.

The space (`U+0020`) is the only whitespace character Zelkova recognises. It separates
tokens, and in a line's leading run it is what [Layout](layout.md) measures. A horizontal tab
is invalid anywhere outside a comment — that is Layout's rule, and the reasoning is there.

Tokens are formed by **maximal munch**: at each point the tokenizer takes the longest run of
characters that can form a token. This is why `1.5` is one float rather than `1`, `.`, `5`,
and why `<=` is one operator rather than `<` followed by `=`. Two tokens that would otherwise
run together are separated by a space.

## Comments

A **line comment** starts at `--` and runs to the end of the line.

```zel expect=ok
module Example exposing ()

-- a line comment
f = 1
```

Because `--` always starts a comment, no operator can contain two consecutive hyphens, and
`a--a` is the single token `a` followed by a comment rather than anything arithmetic:

```zel expect=ok
module Example exposing ()

f a =
  a--a
```

A **block comment** runs from `{-` to the matching `-}`. Block comments **nest**: an inner
`{-` must be closed by its own `-}` before the outer comment can end. Nesting is what makes
commenting out a region safe — a region that already contains a comment stays commented out
as a whole.

A block comment ends exactly at its closing `-}`. Whatever follows on that line is ordinary
source text. A block comment may appear anywhere a space may.

```zel expect=ok
module Example exposing ()

f = {- a note -} 1
```

A comment written ahead of a top-level declaration on the same line moves the declaration's
first token off column 1, just as spaces there would. The line then continues the declaration
above it ([Layout](layout.md#top-level-declarations)), and here that declaration is a complete
module header, so the source is rejected with an error about the line's indentation:

```zel expect=parse-error:LayoutError
module Example exposing (f)

{- a note -} f =
  1
```

```zel expect=ok
module Example exposing ()

{- outer
   {- inner -}
   still outer
-}
f = 1
```

Reaching the end of a file inside a block comment is an error. A stray `{-` cannot delete
the rest of a file without saying so.

```zel expect=parse-error:UnclosedBlockComment
module Example exposing (f)

f = 1
{- oops, never closed
```

A comment beginning `{-|` is an ordinary block comment. The convention that such a comment
documents the declaration below it, and the `@docs` markup used inside the module-level one,
belong to documentation tooling; the compiler discards them like any other comment.

```zel expect=ok
module Example exposing ()

{-| Documentation for f. -}
f = 1
```

Tabs are legal inside a comment of either kind, and only there. See
[Layout](layout.md#tabs-are-legal-only-inside-a-comment).

## Identifiers

An identifier begins with an **uppercase or lowercase letter** and continues with any number
of letters, digits, and underscores. Precisely: the first character is in Unicode general
category `Lu` or `Ll`; each subsequent character is in `Lu`, `Ll`, `Lt`, `Lm`, `Lo`, `Nd` or
`Nl`, or is `_` (`U+005F`).

The first letter decides what kind of thing the identifier names:

| First letter | Names |
|---|---|
| uppercase | a type, a type constructor, or a module |
| lowercase | a value, a function, a function parameter, or a type variable |

A letter that has no case cannot begin an identifier, because there would be nothing for the
language to read off it. Such letters are perfectly good *inside* a name.

```zel expect=ok
module Example exposing ()

type Форма
  = Ronde

aire côté =
  côté
```

`Форма` begins with a Cyrillic capital, so it names a type; `aire` and `côté` begin with
lowercase letters, so they name a function and its parameter. A name may mix scripts freely
after its first character:

```zel expect=ok
module Example exposing ()

fデータ = 1

f = fデータ
```

A name may not *begin* with an uncased letter:

```zel expect=parse-error:UnrecognizedToken
module Example exposing (f)

f x =
  データ
```

Titlecase letters (`Lt` — `ǅ`, `ǈ`, `ǋ`, `ǲ`) are a third case, and Zelkova reads only two.
They may not begin an identifier either, for the same reason, and are ordinary continuation
characters.

```zel expect=parse-error:UnrecognizedToken
module Example exposing ()

ǅoo = 1
```

```zel expect=ok
module Example exposing ()

xǅoo = 1

f = xǅoo
```

### The underscore is not a letter

`_` may appear inside an identifier but may not begin one. On its own it is the wildcard
pattern, and that is what it stays when it is written in front of a name: `_x` is two tokens,
not one identifier.

In a function's parameter list, two tokens are two parameters:

```zel expect=canonical-error:BindingPatternsInvalidLen
module Example exposing (Flag, f)

type Flag
  = On

f : Flag -> Flag
f _x =
  On
```

The annotation promises one argument. `f _x` supplies two patterns — a wildcard and a
variable named `x` — and the mismatch is what the compiler reports. Zelkova has no convention
by which a leading underscore marks a parameter as deliberately unused; write `_` for that.

## Reserved words

Fifteen words are reserved and may never be used as identifiers:

```
as     case   else   exposing   if     import   in
infix  let    module of         then   type
class  instance
```

Eight further words are **soft keywords**. Each is a keyword only in the position listed against
it, and an ordinary identifier everywhere else:

| Word | Keyword in |
|---|---|
| `left`, `right`, `non` | the associativity of an `infix` declaration |
| `foreign` | the header of a [facade](interop.md) module |
| `derived` | the body of an [instance declaration](type-classes.md#an-instance-may-be-derived), and a [derivation](type-classes.md#a-class-says-how-it-is-derived) in a class body |
| `unsafe` | before a signature in an [`unsafe` facade](interop.md#an-unsafe-facade) |
| `where` | the end of a [class](type-classes.md#declaring-a-class) or [instance](type-classes.md#declaring-an-instance) head, where it opens the body |
| `alias` | after `type`, opening a [type alias](types.md#type-aliases) |

These eight read as ordinary vocabulary — a tree module wants `left` and `right`, and a program
modelling another language will want `foreign` — and each sits where one token of context says
which reading is meant, so reserving the word outright would take a useful name. `derived` and
`unsafe` are the two that need the token *after* them rather than the one before: `derived`
alone asks for an instance to be derived, `derived eq` opens the derivation of a member, and
`derived = …` or `derived : …` is an ordinary binding or signature; `unsafe f : …` marks a
facade signature where `unsafe : …` declares a constant of that name. The other six are
keywords only in the position listed against them, and ordinary identifiers everywhere else
where a value is named:

```zel expect=ok
module Example exposing ()

left = 1

right = 2

non = 3

foreign = 4

derived = 5

unsafe = 6

alias = 7

where = 8
```

**Not implemented:** `alias` is an ordinary identifier in every position today: nothing reads it
after `type` ([`LANG-86`](../tickets/lang-86.md)).

`unsafe` does not get the plain-name fallback the other seven soft keywords get. `left`,
`right`, `non` and `foreign` are ordinary identifiers anywhere outside their one keyword
position, with no dedicated rejection for using them elsewhere — a stray one just misparses.
`unsafe` written before a signature is read as the modifier in every module, `module foreign`
facade or not, and a signature so marked outside a facade is rejected: `unsafe f : Int` in an
ordinary module is a canonicalization error, not a name and not a parse error. A facade modifier
only means something where there is a companion for it to be a claim about, and an ordinary
module has none.

```zel expect=canonical-error:UnsafeOutsideFacade
module Example exposing (twice)

unsafe twice : Int -> Int
twice x =
  x
```

No other word is reserved — not even ones a reader arriving from another language might expect,
such as `match` (pattern matching's usual keyword) or `await` (an effect's usual one):

```zel expect=ok
module Example exposing ()

match = 1

await = 2

f = match
```

`true` and `false` are **not** reserved. Zelkova has no boolean literal syntax: `Bool` is an
ordinary union type and `True` and `False` are its constructors, resolved, imported and
shadowed like any other name. `Bool` is also [a scalar type](types.md#scalar-types), which is
a claim about the representation a target gives it and not about its structure.

```zel expect=ok
module Example exposing (Bool, not)

type Bool
  = True
  | False

not : Bool -> Bool
not b =
  case b of
    True ->
      False

    False ->
      True
```

So `true` is available as a variable name:

```zel expect=ok
module Example exposing (f)

true : Int
true = 1

f : Int
f = true
```

## Literals

### Integers

An integer literal is a run of ASCII digits, or `0x` followed by a run of ASCII hexadecimal
digits. There are no digit separators, and no leading `-`: negation is an operator, described
below. A pattern may still write what reads as a negative integer — `-1` matches only that
value — but the sign there belongs to the [pattern grammar](patterns.md#literal-patterns), not
to this token.

```zel expect=ok
module Example exposing ()

count = 42
```

```zel expect=unimplemented
module Example exposing (mask)

mask = 0xFF
```

**Not implemented:** hexadecimal literals are not recognised. `0xFF` is currently read as the
literal `0` applied to a variable named `xFF`, which then fails to resolve — an accident, not
a diagnostic.

How large an `Int` may be is [Evaluation semantics](evaluation-semantics.md#numbers)' rule.
**An integer literal outside `Int`'s range is an error.** It neither wraps nor saturates.

`Int`'s range is not symmetric and a literal carries no sign, so the most negative `Int` has no
literal spelling — its magnitude is one larger than the largest positive `Int`, and a literal of
that magnitude is an error. Arithmetic reaches it by [wrapping](evaluation-semantics.md#numbers).

### Floats

A float literal is a run of digits, a `.`, and a further run of digits — **at least one digit
on each side** — optionally followed by an exponent: `e` or `E`, an optional `+` or `-`, and
a run of digits. An exponent may also follow a bare run of digits with no `.` at all.

```zel expect=ok
module Example exposing ()

ratio = 3.14
```

```zel expect=unimplemented
module Example exposing (avogadro)

avogadro = 6.022e23
```

**Not implemented:** exponents are not recognised. As with hexadecimal above, `6.022e23`
currently parses as an application of `6.022` to an unresolvable `e23`.

Requiring a digit on each side of the point is what keeps `.` usable as punctuation. What a
float literal *denotes* — the binary64 value it rounds to, and what becomes of one whose value
does not fit — is [Evaluation semantics](evaluation-semantics.md#numbers)'s rule, not this
section's.

`f = 1.` is an error:

```zel expect=parse-error
module Example exposing ()

f = 1.
```

### Characters

A character literal is a single character between single quotes. The character may be written
directly, except a backslash, which begins an escape sequence. The escape sequences are:

| Escape | Means |
|---|---|
| `\n` | line feed |
| `\r` | carriage return |
| `\t` | horizontal tab |
| `\\` | backslash |
| `\'` | single quote |
| `\"` | double quote |
| `\u{H…}` | the character whose code point is the hexadecimal number `H…` |

In `\u{H…}`, `H…` is one to six ASCII hexadecimal digits, of either case, that name a [Unicode
scalar value](types.md#scalar-types). Any other number of digits is an error, as is a surrogate
or a number above U+10FFFF. A `\` that begins none of these sequences is an error. A character
literal and a [string](#strings) follow the same escape rules.

```zel expect=ok
module Example exposing ()

letter = 'a'
```

```zel expect=ok
module Example exposing ()

newline = '\n'
```

```zel expect=ok
module Example exposing ()

carriageReturn = '\r'

tab = '\t'

backslash = '\\'

singleQuote = '\''

doubleQuote = '\"'

smiley = '\u{1F600}'
```

A backslash alone does not close the literal: `'\'` is unclosed, since its `\'` is the
escaped single quote.

```zel expect=parse-error:CharNotClosedError
module Example exposing ()

backslash = '\'
```

A character literal holds one Unicode scalar value. `'\u{1F600}'` is a single character.

An unknown escape is rejected:

```zel expect=parse-error:InvalidEscape
module Example exposing ()

letter = '\q'
```

So is a surrogate:

```zel expect=parse-error:UnicodeError
module Example exposing ()

surrogate = '\u{D800}'
```

### Strings

A string literal is a run of characters between double quotes, using the same escapes as
[character literals](#characters).

```zel expect=ok
module Example exposing ()

greeting = "hello"

quoted = "she said \"hi\"\n\u{1F600}"
```

A backslash that is to stand for itself is written `\\`, so `"C:\docs"` is an error:

```zel expect=parse-error:InvalidEscape
module Example exposing ()

path = "C:\docs"
```

The six-digit limit of `\u{H…}` counts leading zeroes, so a seventh digit is an error here:

```zel expect=parse-error:UnicodeError
module Example exposing ()

letter = "\u{0000041}"
```

A string may not contain a line ending, even after a backslash: one reached before the closing
quote leaves the string unclosed.

```zel expect=parse-error:StringNotClosedError
module Example exposing ()

broken = "one
two"
```

A **multi-line string** is delimited by `"""` and may contain line endings and unescaped
double quotes. The same escapes apply.

```zel expect=unimplemented
module Example exposing (poem)

poem =
  """
  one
  two
  """
```

**Not implemented:** the multi-line form is not recognised, and the block above is rejected as
an unclosed single-line string. [`docs/tickets/lang-79.md`](../tickets/lang-79.md) tracks it.

## Operators

An operator is a run of one or more of these characters:

```
! # $ % & * + - . / < = > ? @ ^ | ~ :
```

Operators are subject to maximal munch like every other token, so `a<=b` is `a`, `<=`, `b`,
and an operator only ends where a character outside that set begins. Two consecutive hyphens
start a comment, so no operator may contain `--`. `\` opens a
[lambda](expressions.md#lambdas) and is not an operator character.

**Known gap:** the compiler still reads `\` as an operator character, so it accepts an operator
spelled with one ([`docs/tickets/lang-34.md`](../tickets/lang-34.md)):

```zel expect=ok
module Example exposing ()

infix left 5 (/\) = both

both a b =
  a
```

Seven spellings are punctuation rather than operator names, and may not be declared or
redefined:

| Spelling | Means |
|---|---|
| `=` | binds a declaration to its body |
| `:` | introduces a type annotation |
| `\|` | separates the variants of a `type` declaration |
| `->` | a function type, and a `case` branch |
| `.` | separates the parts of a qualified name |
| `..` | "everything", in an `exposing` list |
| `=>` | separates a signature's constraint context from its type |

Every other spelling is available. An operator has no meaning of its own: it is a name, bound
by an `infix` declaration to an ordinary function, and its precedence and associativity are
declared there rather than built in.

```zel expect=ok
module Example exposing ()

infix left 6 (|+|) = combine

combine a b =
  a
```

A reserved spelling cannot be given one:

```zel expect=parse-error:UnexpectedToken
module Example exposing ((|), f)

infix left 6 (|) = f

f a b = a
```

`-` is *not* reserved: it is an ordinary operator name, and `Basics` binds it to subtraction
like any other.

### Prefix negation

A `-` written directly before an expression, where no left operand is available, is **prefix
negation**: `-e` applies [`Basics`' `negate`](expressions.md#prefix-negation) to `e`, and has
the type of `e`, which must be a numeric one. It is not subtraction against an implied zero, and nothing about it is special-cased to
literals — `-x` negates the variable `x`, and `-1` negates the literal `1` rather than being a
literal of its own. A [pattern](patterns.md#literal-patterns) carries a sign differently. Where
a `-` has a left operand and where it does not is
[Expressions](expressions.md#prefix-negation)' subject.

```zel expect=ok
module Example exposing ()

opposite : Float -> Float
opposite n =
  -n
```

## Punctuation

Beyond the seven reserved operator spellings above, these characters are tokens in their own
right:

| Token | Used for |
|---|---|
| `(` `)` | grouping, tuples, and naming an operator |
| `,` | separating tuple elements and `exposing` entries |
| `_` | the wildcard pattern |
| `[` `]` | list literals and list patterns |
| `{` `}` | records |

```zel expect=ok
module Example exposing ()

f = [1, 2]
```

```zel expect=ok
module Example exposing ()

f = { a = 1 }
```

[Lists](lists.md) and [Records](records.md) specify their syntax; what this section fixes is
that the characters are spoken for, and so unavailable as operator characters.

## Numeric literals that are rejected

An integer literal outside [`Int`'s range](#integers) is rejected:

```zel expect=parse-error:IntegerOverflow
module Example exposing (f)

f = 99999999999999999999
```

A numeric literal may contain at most one `.`; a second one followed by a digit is an error:

```zel expect=parse-error:MultipleDecimalPoints
module Example exposing (f)

f = 1.2.3
```

A `.` that no digit follows is not part of the literal. `1.name` is the literal `1` followed by a
[field access](records.md#reading-a-field), and `1.5.name` is the literal `1.5` followed by one; a
number is not a record, so each is a type error.

**Known gap:** the second is rejected as a malformed number, before the type checker sees it
([`docs/tickets/err-29.md`](../tickets/err-29.md)):

```zel expect=parse-error:MultipleDecimalPoints
module Example exposing ()

f = 1.5.name
```

A numeric literal may not continue into a non-ASCII digit. `1١` looks, to a human, like two
digits in a row — the second is `١`, `U+0661 ARABIC-INDIC DIGIT ONE` — but only the ASCII
digits `0`-`9` are recognised:

```zel expect=parse-error:NonAsciiDigit
module Example exposing (f)

f = 1١
```

An `infix` declaration's precedence is a numeric literal too, and the range it may take is
[Declarations](declarations.md#precedence-is-0-through-9)' rule rather than this chapter's.
