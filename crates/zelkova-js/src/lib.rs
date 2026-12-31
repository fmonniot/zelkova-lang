//! The JavaScript backend: one checked module in, the text of one ES module out.
//!
//! [`emit`] reads the [`ir::Module`] a [`CheckedModule`] carries, beside the
//! [`canonical::Module`] it was built from for the one thing the IR does not hold — which
//! names the module exports. It produces text and writes nothing: `compile_package` writes
//! it, to the path [`module_file`] gives, once the whole build has checked and emitted.
//!
//! # The shape of an emitted module
//!
//! In this order, each section separated from the next by a blank line and left out when
//! it is empty:
//!
//! 1. **Imports** — the runtime helpers the module calls, from the runtime module
//!    ([`RUNTIME`]), then its companion's exports for a facade, then one named import per
//!    value another module declares, from that module's package.
//! 2. **Hoisted constructors** — one `const` per constructor of no arguments this module
//!    declares, then one per such constructor of another module's that it mentions, which
//!    every mention of it refers to ([`DEC-18` decision
//!    4](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#4--a-constructor-of-no-arguments-is-hoisted-to-one-module-level-constant)).
//! 3. **Functions** — in a facade, first the union predicates its boundary checks call
//!    ([*The boundary check*](#the-boundary-check)), in name order, and the union conversions
//!    its lists need ([*A list*](#a-list)), in name order; then one `function`
//!    per declaration that takes parameters, with exactly as many JavaScript parameters
//!    as it was written with ([`DEC-18` decision
//!    3](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#3--a-function-emits-as-a-plain-n-ary-function-and-currying-is-a-runtime-helper)),
//!    then the same for each member of an instance and each specialisation
//!    ([*Classes, instances and specialisations*](#classes-instances-and-specialisations)).
//!    A declaration whose annotation has a constraint has none.
//! 4. **Parameterless bindings** — one `const` each, in
//!    [`ir::initialisation_items`]: the declarations in
//!    [`ir::Module::initialisation_order`], the members of an instance that take no
//!    parameter and the specialisations that take none among them, so that each is
//!    initialised after every other one it depends on — the ones it mentions, and the ones a
//!    function it mentions reaches — and no `const` is read before it is initialised. A
//!    second name for a declaration a local hides ([*A declaration a local
//!    hides*](#a-declaration-a-local-hides)) is a `const` of this section too.
//! 5. **Exports** — one `export { … }`, in two runs each in name order. The first is
//!    each value the module has to export, by its Zelkova name: what the `exposing` header
//!    names, and what a copy of the module's code placed in another module mentions
//!    ([*Exports*](#exports)). The second is the function of each instance member the
//!    module declares.
//!
//! # Exports
//!
//! `exposing` is a rule about what another module's *source* may write, and canonicalization
//! holds every module to it, whatever the emitted `export` lists. What that list holds is a
//! JavaScript matter: it is what the header exposes, each instance member, and whatever a
//! constrained declaration, an instance binding or a derivation's binding of the module
//! mentions at top level ([`ir::mentioned_by_copies`]). A copy of such a body is placed in
//! the module that uses it, which imports what it names from here, and a name the header does
//! not expose has to be exported all the same for that import to link. A derivation's bindings
//! are placed in the members of the instances that derive them, so they are among the bindings
//! the rule reads. A constrained declaration has no function under its own name and is never
//! exported, whatever the header says.
//!
//! # Classes, instances and specialisations
//!
//! A class has no code: its members are not values of any module, and every use of one is
//! resolved to a function by [`ir::specialise`], which the caller runs over every module of the
//! build before any is emitted. No dictionary is built or passed
//! ([`DEC-2` decision 7](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-2.md#7--dictionaries-are-erased-by-specialisation-not-passed)).
//!
//! - **An instance's member** is an ordinary function of the module that declares the
//!   instance, emitted once, as a `const` when it takes no parameter, and exported. Its name
//!   is built from the class, the head and the member and cannot be a name a source file
//!   writes: `$instance$`, then the class's package, module segments and name, then the
//!   head — a declared type written the same way, or `tuple2`, `tuple3` or `unit` — then the
//!   member, joined by `$` (`instance_member_name`). A use of a member at a type whose
//!   instance has no context is a direct reference to it, imported under that name from the
//!   instance's module where that is another.
//! - **A specialisation** is a function of the module that uses it, `$spec$`, its place in
//!   [`ir::Module::specialisations`] and the declaration's name — `$spec$0$min`
//!   (`specialisation_name`). It is emitted into the using module and not into the one that
//!   declares the function, because the instance it calls may be declared by a module that
//!   imports that one, and `Basics` could not import `App`. An instance with a context has
//!   members that are specialised like any other function.
//!
//! The call rule does not change. A specialisation has the arity its declaration was written
//! with, a saturated call of it is a direct call, and one used as a value is `$curry`'d; an
//! instance's member is called the same way, at the arity its binding was written with.
//!
//! **Two modules that use one key each carry a copy.** For a function that is code written
//! twice and nothing a program can observe. For a constrained binding with no parameters it is
//! one evaluation for each module that uses it, where [the chapter says
//! "once"](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#a-binding-with-no-parameters-is-evaluated-once);
//! a Zelkova value has no identity, so what differs is the work done and never an answer. A
//! reading of that promise that covers it is a `SPEC-` ticket to file and not a design to
//! change here.
//!
//! # Representations
//!
//! An `Int` literal is a `BigInt` (`1n`), since [`Int` is 64
//! bits](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#numbers); a `Float` is a number, a
//! `Char` a one-character string and a `String` a string. `True` and `False` — the
//! constructors of [`scalars::BOOL`], recognised by the union's qualified name — are
//! `true` and `false`.
//! `()` is `undefined` ([The unit value crosses as
//! `undefined`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-unit-value-crosses-as-undefined)) and a
//! pattern that names it, at any depth, tests nothing and binds nothing — `undefined`
//! among `RESERVED` is what keeps a Zelkova binding of that name from changing what a `()`
//! in its scope reads as. Every other union value is `{$: "Ctor", a: …, b: …}`, arguments
//! in declaration order ([A union crosses as a tagged
//! value](https://francois.monniot.eu/zelkova-lang/spec/interop.html#a-union-crosses-as-a-tagged-value)); a
//! constructor's arguments past the 26th continue `aa`, `ab`, … — see `field`. A tuple
//! is an array.
//!
//! **A record is a plain object keyed by its labels and by nothing else**: `{ x = 1, y = 2 }`
//! is `{x: 1n, y: 2n}`, with no `$` to tell it from a union value — a label is never `$`,
//! and a record is never read by `$`. The key is the label as the source spells it. A label
//! is not a binding, so `mangle` never touches it: `{ new = 1 }` is `{new: 1n}` and
//! `r.new` reads it, `constructor` and `toString` are the record's own fields where
//! every object inherits a property of that name, and a label that is not a bare ASCII
//! identifier is a string-literal key, `r["é"]` (see `property` and `key`). The
//! fields stand in the order they were written, which is the order they are evaluated in
//! ([Order of evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation)): an
//! object literal evaluates its entries as they stand.
//!
//! - A **field access** is a property read, `r.name`, and chains as one: `r.centre.x`.
//! - An **accessor** is a function of one parameter, `(r) => r.name`, called one argument at
//!   a time like any function value, so [*Calls*](#calls) needs no rule of its own for it;
//!   as the function of a call it is parenthesised.
//! - An **update** is an object literal that begins by spreading the record updated and
//!   continues with the fields written, `{...r, x: 1n}`. The record is evaluated once, ahead
//!   of every field, and the spread copies its own enumerable properties into a new
//!   object, so the one it was copied from is never written to. A record the emitter built
//!   has only enumerable own properties, and one a companion returned has been checked to
//!   have them for each label ([*The boundary check*](#the-boundary-check)). A label the
//!   update names replaces the copied one.
//! - A **record pattern** tests nothing of its own: a record has one shape, so
//!   [`ir::decision_tree`] holds a test for an entry's sub-pattern only, and reaches it by
//!   a [`Step::Field`], which `occurrence_expr` writes as the same property read an access
//!   is.
//!
//! [Equality is structural](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#what-structural-equality-computes),
//! and `==` is `Eq`'s member, which a derived instance computes by walking a union's
//! arguments and a tuple's elements. A record has no instance: `ir::specialise` answers
//! `==` at one with a function of the module that uses it, which compares the fields in
//! label order, so a record is compared by an ordinary call and the emitter has no case
//! of its own for it.
//!
//! A constructor is not exported. An importer that builds one builds its own object of
//! the same shape, and hoists its own constant for one of no arguments. [Equality is
//! structural](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#what-structural-equality-computes),
//! so nothing observes which module allocated it.
//!
//! # Calls
//!
//! An application whose IR node is [`Saturation::Saturated`] is a direct call,
//! `f(a, b)`, or for a constructor the object itself. Every other application calls a
//! *function value*, one argument per JavaScript call: `g(a)(b)`. What makes that
//! correct is that every function value the emitted code hands around accepts being
//! called one argument at a time. A declaration of two or more parameters — this
//! module's or another's — and a constructor of two or more arguments, is `$curry(f, n)`
//! wherever it is used as a value rather than called, so a partial application such as
//! `pick 1` is `$curry(pick, 2)(1n)`; a one-parameter function already takes its
//! argument one at a time. A function a `let` binds follows the same rule ([*A
//! `let`*](#a-let)).
//!
//! A lambda is an arrow function of one parameter, `(x) => x`, so it accepts exactly that,
//! and one written with several parameters is one arrow function for each, `(x) => (y) => x`,
//! as `\x -> \y -> x` is ([Lambdas](https://francois.monniot.eu/zelkova-lang/spec/expressions.html#lambdas)). Applied to fewer
//! arguments than it writes it answers the next arrow function, and applied to more it hands
//! them on, one call each, with no help from `$curry`. It holds the values its
//! body names from around it, which a declaration emitted as a loop has to arrange for (see
//! `Emitter::binding`). An object literal as its body is parenthesised, since a `{` after
//! `=>` opens a block.
//!
//! A value another module declares is called the same way as one of this module's
//! ([`ir::ReferenceKind::Foreign`] carries its arity). A module exports each declaration
//! as it emitted it — a declaration with parameters as the plain n-ary `function`, a
//! parameterless binding as its `const` — and its [`Interface`](zelkova_compiler::Interface)
//! records how many parameters each takes, so an importer's `Lib.pick a b` is a direct
//! call of its import, `app$Lib$pick(a, b)`, as `pick a b` is inside `Lib`. A
//! parameterless binding has arity 0 and is called one argument at a time wherever it
//! is called, which is why a binding whose value is a function of two or more
//! parameters, such as `add = Lib.addInt`, holds that function `$curry`'d. `std/core`
//! writes such a declaration with its parameters, `add a b = Lib.addInt a b`, so that a
//! call of it is direct.
//!
//! One argument per call is also what keeps the [order of
//! evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation): `g a b`
//! applies `g a` before it evaluates `b`, and `g(a)(b)` does too where `g(a, b)` would
//! not. Nothing here reorders a subexpression, and [nothing
//! short-circuits](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#nothing-short-circuits):
//! `&&` and `||` reach this module as ordinary applications of the functions their
//! `infix` declarations name, so they are emitted as calls, never as JavaScript's own
//! operators.
//!
//! # A facade
//!
//! [`emit`] answers a module for a `module foreign` facade too, so that an importer
//! needs no special case. Every [`unsafe`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-unsafe-facade)
//! declaration becomes forwarding code that imports the companion's export under an
//! alias and calls it with exactly the parameters the signature's arrow count gives —
//! a plain function at arity one or more, a `const` at arity zero — the same
//! [plain-parameter-list promise](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-javascript-companion)
//! an ordinary declaration's call already keeps. [`Error::MissingCompanion`] is
//! answered instead when the caller says no companion sits beside this module for the
//! target being built ([*A facade names a boundary, not a
//! backend*](https://francois.monniot.eu/zelkova-lang/spec/interop.html#a-facade-names-a-boundary-not-a-backend)) —
//! [`emit`] has no path of its own to check that with, so the caller decides.
//!
//! A signature not marked `unsafe` declares an effect
//! ([An effectful facade](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-effectful-facade)), and its
//! forwarding code builds a `Task` instead of calling the companion: the `Task`'s run
//! function calls the runtime's `$effect` with a function that calls the companion, the
//! predicate of the payload type `a` of the signature's `Task (Result Failure a)` (`null`
//! for a `()` payload, which is discarded), the export's name and the continuation it was
//! handed. The companion is therefore called when the `Task` is run, never when it is built,
//! and `$effect` is what catches a throw or a rejection as `Err (Threw ..)` and turns a
//! value that fails the predicate into `Err (Malformed ..)`
//! ([DEC-22 decision 4](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-22.md#4--the-wrapper-is-one-runtime-helper-and-a-synchronous-companion-continues-synchronously)).
//! The emitted text builds the `Task` as `{$: "Task", a: ($k) => $effect(..)}` and knows
//! nothing of `Done`. A facade constant naming a `Task` gets the same `Task`, as one
//! module-level `const`, and its companion export is called with no arguments each time the
//! `Task` is run ([DEC-22 decision
//! 7](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-22.md#7--a-facade-constant-naming-a-task-gets-the-same-wrapper-with-no-arguments)).
//!
//! The companion is imported from [`companion_file`], beside the facade's own emitted
//! file and renamed so that the two do not share one path.
//!
//! # The boundary check
//!
//! A value a companion hands back is run through the predicate of the type its signature
//! declares ([Which types may cross the
//! boundary](https://francois.monniot.eu/zelkova-lang/spec/interop.html#which-types-may-cross-the-boundary)): the
//! forwarding code binds the companion's result to `$returned` and returns it — unchanged,
//! unless its type holds [a list](#a-list) — when the predicate holds, and calls the
//! runtime's `$abort` otherwise, naming the
//! export — module and value — whose companion returned it ([When a program
//! aborts](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#when-a-program-aborts)). An
//! effectful facade's `$effect` runs the same predicate over the payload and routes a
//! failure to `Err (Malformed ..)` where this check aborts.
//!
//! **A companion that throws aborts too.** The call to the companion is inside a `try`
//! whose `catch` calls `$abort` with `` `Module.name`'s companion threw `` and, for a
//! thrown `Error`, `: ` and its `message`; a thrown value that is not an `Error` is
//! named as `a value that is not an `Error``, never converted to a string. Only the call
//! is inside the `try`, so the `$abort` of a failed check is not one it catches. A result
//! of `()` has the same `try` around a call whose answer is then discarded. A facade
//! constant has no call: the companion's exported value is what it forwards.
//!
//! **Only the result is checked.** An argument on its way out to the companion is a
//! Zelkova value the type checker already proved to be of its declared type, so no predicate
//! is run over it.
//!
//! **A result of `()` is discarded, not checked**: the companion is called, and the
//! forwarding code returns `undefined` whatever it answered ([The unit value crosses as
//! `undefined`](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-unit-value-crosses-as-undefined)). A
//! facade constant of type `()` is `undefined`, its export still imported so that a
//! companion missing it fails to link.
//!
//! Every other admitted type is decided by an expression over the value, built by
//! `Predicates::test`: a scalar by its `typeof` — an `Int` also by `BigInt.asIntN(64, v)
//! === v`, which holds exactly for a `bigint` the 64-bit range holds, and a `Char` by
//! being a string of exactly one code point — a tuple as an array of its length whose
//! elements each pass, and a `()` nested anywhere as `v === undefined`. A union is
//! decided by a function of its own, `$is$<package>$<module>$<union>` (see `predicate`),
//! emitted into the facade that needs it: it reads `$` against the declaration's
//! constructors and checks each argument against the type that constructor declares for
//! it, and it takes one predicate per type variable of the union, so `Maybe Int` is
//! `$is$…$Maybe(v, ($v0) => …)`. A recursive union's function calls itself, except
//! that a constructor whose last argument is the union at its own variables
//! (`ends_in_itself`) tests its other arguments and goes round a `for (;;)` loop on the
//! last, so a chain through such a last argument costs no stack; a recursion through any
//! other argument, or through a second union, still takes a frame per level. The walk
//! terminates because a Zelkova value holds no cycle, and it costs the size of the value at
//! every crossing. A companion can still return an object that holds itself: the loop
//! answers `false` for one that does so along those last arguments (Brent's cycle check).
//!
//! A record is decided by what it has and by what it has not: an object that is not an
//! array and not `null`, whose own keys are the record's labels and no others, each
//! field passing the predicate of its own type. "No others" is `Reflect.ownKeys(v).length`
//! — which counts symbol keys and non-enumerable properties as well as the enumerable
//! strings `Object.keys` lists — equal to the number of labels, and each label is then
//! found by `Object.hasOwn`, which looks at the value's own properties and so never finds
//! the `toString` every object inherits. `Object.keys(v).length` is asked to equal the
//! number of labels too, so every label is an enumerable own property: the update's
//! spread copies only those. A field of type `()` is present, holding
//! `undefined`: `Object.hasOwn` is what tells it from one that is missing, which
//! `v.f === undefined` could not ([`DEC-21`](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-21.md)). Nothing else
//! is asked of the object: one with a prototype of its own or one that is frozen is
//! admitted when its own keys are right. A field's value is read where it is tested and
//! again where the program reads it, so a getter or a `Proxy` that answers differently
//! the second time is admitted all the same: the predicate decides the value it saw, not
//! that a property keeps it. Fields are tested in label order, the order
//! `canonical::Type::Record` holds them in.
//!
//! The declaration a union predicate is read off is the one its declaring module
//! canonicalized — every constructor of it, whether or not the module exposes them —
//! which is why [`emit`] is handed [`Unions`], every union of the build, rather than
//! reading the facade's imports: an importer's view of an opaque type has no
//! constructors. A result type with no predicate at all is [`Error::NoPredicate`].
//!
//! # A list
//!
//! A list is a `Cons` chain in the program and an array on the companion's side
//! ([Which types may cross the
//! boundary](https://francois.monniot.eu/zelkova-lang/spec/interop.html#which-types-may-cross-the-boundary)), so forwarding code
//! converts it, both ways and wherever it sits in the signature's type. `Unions::is_list`
//! says which union is the list: `std/core`'s, by its qualified name.
//!
//! - **The predicate** is the runtime's `$isArrayOf(v, ($v0) => …)`: an array with no hole in
//!   it, each element passing.
//! - **An argument** is converted ahead of the call and outside its `try`, into a `const`
//!   `$argument0`, `$argument1`, … that the call is given in the parameter's place. An
//!   effectful facade converts inside its `Task`'s run function, so each run hands the
//!   companion a new array for each list.
//! - **A result** is checked whole and then converted, so a value that fails its check is
//!   never partly converted. An effectful facade hands `$effect` the conversion as its last
//!   argument.
//!
//! `Conversions::convert` builds the expression. A list is the runtime's `$listToArray(v)` or
//! `$arrayToList(v)`, given a function converting an element when the element's type holds a
//! list too; both are loops, so a list's length costs no stack. A tuple and a record holding a
//! list are built again around the converted parts, and a union is converted by a function of
//! its own (`conversion`). Where a union has a constructor whose last argument is itself
//! (`ends_in_itself`), its function is a loop: it builds that constructor's value with the
//! last field still to be filled, and fills it on the next turn, returning only once the
//! whole value is built. Nothing the companion returned is written to.
//!
//! **What holds no list is not converted.** A type no list can be in emits what it would
//! without this section, and inside a type that holds one, a part that holds none — an `Int`
//! beside the list in a tuple, a `Maybe Int` element, a constructor with no list in it — is
//! the same JavaScript value on both sides. `Conversions::holds_list` decides it, for a union
//! by its constructors and the arguments it is applied to: `Maybe Int` holds none and
//! `Maybe (List Int)` does.
//!
//! # A `case`
//!
//! [`ir::decision_tree`] turns a `case`'s branches — and a parameter written as a
//! pattern, which the IR holds as a single-branch match on it
//! ([`ir::CaseForm::Parameter`], or [`ir::CaseForm::LambdaParameter`] for a lambda's) and
//! which reaches `Emitter::case_expression` the same way — into the [`Decision`] tree a
//! backend walks instead of re-deriving which test distinguishes which branch.
//! `Emitter::case_expression` binds the scrutinee to
//! `$scrutinee` once, since the tree tests it more than once and re-evaluating it per
//! test would evaluate it once per test — observable through non-termination ([Order of
//! evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation)) — and
//! walks the tree into an `if`/`else` chain inside an immediately invoked function,
//! since a `case` is an expression and JavaScript's `if` is a statement. A
//! [`Decision::Test`] becomes an `if` on the value `occurrence_expr` reads off
//! `$scrutinee`: `.$ === "Ctor"` for a constructor, an equality check for a literal;
//! the value it reads is `.a` for a constructor's argument, `[0]` for a tuple's element and
//! `.label` for a record's field, and a record pattern is no test of its own. A
//! [`Decision::Shared`] — a branch of several tests, and the one tree they all fall back
//! to — is the branch's `if`s with no `else`, followed by the fallback: a test that fails
//! runs on to it, and the text grows with the branches and not with their product. A
//! fallback of one name or one short literal is written in each `else` instead. A
//! [`Decision::Leaf`] declares its bindings as `const`s ahead of a `return`, all of it
//! inside its own block — a binding may repeat a name the scrutinee expression reads
//! ([Variable patterns](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#variable-patterns)), and without
//! that block the two would share a scope, putting the earlier read in the later
//! binding's temporal dead zone. A [`Decision::Fail`] — the fall-through at the end of
//! the tests, which no value reaches because [coverage is
//! checked](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#two-outcomes) — calls the runtime's
//! `$abort`, naming the declaration the `case` was written in and, for a parameter
//! written as a pattern, saying so rather than naming a `case` the source never wrote.
//!
//! That is the account of a `case` anywhere but on the path to a call the IR marks as a
//! declaration's own tail call. Such a `case` is not an immediately invoked function —
//! a `continue` does not cross one — but the statements of the same tree inside the
//! declaration's `for (;;)` loop (`Emitter::case_statements`), where a leaf's bindings
//! stand ahead of whatever its body emits as statements: a `return`, or the marked call's
//! `continue`. `Emitter::binding`'s doc comment, under *A declaration that calls itself in
//! tail position*, is the account of the loop.
//!
//! # A `let`
//!
//! A `let` is a scope of its own: a block, `{ … }`, whose last statement returns the
//! expression after `in`. Where the emitter is already writing statements that end in a
//! `return` — the body of a function, the body of a `case` branch, a path through a loop —
//! the block is one of those statements (`Emitter::returned`, `Emitter::tail`). Anywhere
//! else, a `let` is an operand of some expression, and the block is the body of an
//! immediately invoked arrow function, `(() => { … })()`. The bindings are never lifted into
//! the enclosing scope, so a name one binds shadows what the source says it shadows: a
//! JavaScript block's `const`s and functions are in scope through the whole of it, as a
//! `let`'s bindings are. What it does not shadow is a function an operator reaches ([*A
//! declaration a local hides*](#a-declaration-a-local-hides)).
//!
//! - **Functions first.** A binding whose value is a function, written with parameters or as
//!   a lambda, is a `function` of the block. All of them stand ahead of every other binding,
//!   whichever group of [`ir::TypedTermKind::Let`] holds them, since the groups of one cycle
//!   name each other in both directions. Making a function evaluates nothing, so this moves no
//!   evaluation.
//! - **Then the values**, one `const` each, in the order of the groups, which is dependency
//!   order for them: a value is in no cycle. A value that reaches another through a function
//!   stands after it, so no function reads a `const` before it is initialised. Each is
//!   evaluated there whether or not anything uses it
//!   ([*`let` follows the same
//!   rule*](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#let-follows-the-same-rule)).
//! - **A destructuring binding** is the `const` of the value it takes apart, `$let1`, and
//!   then one `const` per variable that reads its part, `const x = $let1[0];`. A pattern
//!   with no variable, `_` alone apart, has one `const` that is the value again,
//!   `const $let2 = $let1;`. Nothing is tested, because canonicalization has rejected a
//!   pattern that can fail.
//! - **A function that calls itself in tail position** is a loop, written as a declaration's
//!   is (`Emitter::function`).
//! - **A function of no arguments that a tail call jumps to**, which the
//!   `ir::tail` module's doc comment is the account of, is a labelled
//!   block and the function's body after it, and no function unless something else names it
//!   (`Emitter::jumping_let`).
//!
//! A `let`-bound function is n-ary like a declaration, and a call that supplies all of its
//! arguments is a direct call; the IR records no arity for a local name, so the emitter keeps
//! the ones in scope itself (`Emitter::locals`).
//!
//! # A declaration a local hides
//!
//! A local of the source is emitted under its own name and so is a declaration of the module,
//! and JavaScript's scoping between them is the source's for every name the source writes. An
//! operator is no such name: it stands for the function its `infix` declaration gives, whatever
//! is in scope where it is written, so with `infix left 6 (<+>) = plus` the parameter of
//! `f plus = plus <+> 1` hides `plus` from `f` and not from `<+>`. A reference to a declaration
//! of this module that stands inside a local of its name, whichever phase wrote it, is
//! therefore emitted as `$top$plus`, and the module holds one `const $top$plus = plus;` for each
//! declaration so reached (`Emitter::top_level`). The declaration and its export keep their
//! names, every other mention of it is `plus`, and a module where no such reference stands has
//! no such constant.
//!
//! The constant of a function stands ahead of every parameterless binding, since a `function`
//! is in scope from the start of the module, and that of a parameterless binding right after it,
//! so either is initialised before anything that runs can read it.
//!
//! # What is refused
//!
//! [`emit`] answers an [`Error`] rather than a module missing a part: for a declaration
//! with no IR ([`ir::Module::unchecked`]), for a binding of a class's derivation the type
//! checker could not check ([`Error::UncheckedDerivation`]), for a facade declaration with no type signature,
//! for a facade signature not marked `unsafe` whose result is not `Task (Result Failure a)`,
//! for a facade with no companion for the target being built, for a facade result no
//! predicate can decide, for an instance the type checker rejected ([`Error::RejectedInstance`]),
//! for a reference that still asks for an instance because [`ir::specialise`] did not
//! resolve it ([`Error::Unspecialised`]), and for a name that did not resolve
//! ([`Construct::Hole`]). A class is not refused for having
//! no code, only for a derivation binding the type checker could not check. Neither is a
//! constrained declaration, which is emitted where it is specialised.

use std::collections::{BTreeMap, BTreeSet, HashMap};
use std::path::PathBuf;

use zelkova_compiler::canonical::{self, ExportType, Exports, HeadName, Value};
use zelkova_compiler::ir::{
    self, CaseForm, Decision, Item, LiteralValue, Occurrence, Outcome, ReferenceKind, Saturation,
    Step, TypedLetTerm, TypedTerm, TypedTermKind, decision_tree, local_function,
};
use zelkova_compiler::name::{Name, QualName};
use zelkova_compiler::source::files::SourceFileId;
use zelkova_compiler::typer::Type;
use zelkova_compiler::{CheckedModule, ModuleName, PackageName, PhaseError, SpanLabel, scalars};
use zelkova_syntax::position::NodeSpan;

// Public because `output::Error` is reachable from the public `zelkova::BuildError::Output`,
// and the driver writes a build through `write`.
pub mod output;

// ── Errors ────────────────────────────────────────────────────────────────────

/// Why a module could not be emitted.
#[derive(Debug, Clone, PartialEq)]
pub enum Error {
    /// A `module foreign` facade with no companion for the target being built
    /// ([*A facade names a boundary, not a
    /// backend*](https://francois.monniot.eu/zelkova-lang/spec/interop.html#a-facade-names-a-boundary-not-a-backend)).
    ///
    /// [`emit`] has no path of its own to check a companion's presence on disk with —
    /// its caller does, and says so through [`emit`]'s `has_companion` parameter.
    MissingCompanion { module: Name, target: &'static str },
    /// A test companion's string literal that names the companion of a facade of the same
    /// package's `src/` by a path other than the one the build rewrites
    /// ([`test_companion_import`]), so it is copied as written and reaches nothing in the
    /// build ([`unrewritten_test_companion_imports`]).
    ///
    /// Raised by the driver, which holds the companion's text; [`emit`] never sees it.
    /// There is no label: a position in a `.mjs` file is not a position in any source the
    /// diagnostic renderer holds.
    UnrewrittenCompanionImport {
        /// The test facade whose companion holds the literal.
        module: Name,
        /// The literal, without its quotes, as written.
        literal: String,
        /// The facade of `src/` whose companion it reaches.
        target: Name,
        /// The spelling the build rewrites: [`test_companion_import`]'s first element.
        expected: String,
    },
    /// A facade signature not marked `unsafe` whose result type is not `Task (Result
    /// Failure a)`, so there is no payload for the wrapper to check
    /// ([An effectful facade](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-effectful-facade)).
    /// Canonicalization refuses such a signature first
    /// (`canonical::Error::FacadeResultNotEffect`); this is what is left if one reaches
    /// the backend anyway.
    NotAnEffect { name: Name, span: NodeSpan },
    /// A facade declaration the canonical module holds no type signature for, so there
    /// is no result type to build a wrapper or a boundary check from. Canonicalization
    /// refuses an unannotated facade declaration first; this is what is left if one
    /// reaches the backend anyway.
    NoSignature { name: Name, span: NodeSpan },
    /// A declaration the typer could not check has no IR to emit, and a module emitted
    /// without it would be missing a value its source declares.
    Unchecked { name: Name, span: NodeSpan },
    /// A binding of a derivation of one of the module's classes that the typer could not
    /// check ([`ir::Module::unchecked_derivations`]). The class has no code of its own, but
    /// a module emitted with it would hold a derivation nothing checked.
    UncheckedDerivation {
        /// The class, as the module declares it.
        class: Name,
        /// The member the derivation is for.
        member: Name,
        /// The binding, `combine`.
        binding: Name,
        span: NodeSpan,
    },
    /// A facade signature whose result type has no predicate, so the value its
    /// companion hands back cannot be checked ([Which types may cross the
    /// boundary](https://francois.monniot.eu/zelkova-lang/spec/interop.html#which-types-may-cross-the-boundary)).
    ///
    /// No signature that canonicalized reaches this with [`Unpredicated::Function`]:
    /// `canonical::Error::FacadeTypeNotAdmitted` refuses a function type in the signature
    /// and in the constructors of every union it names. It is the guard for a module
    /// canonicalized against an interface that left out what its unions hold
    /// (`Interface::uncrossable_unions`), as a hand-built one can. `constructor` is
    /// the innermost constructor the offending type was declared in, when it was one.
    NoPredicate {
        name: Name,
        span: NodeSpan,
        found: Unpredicated,
        constructor: Option<QualName>,
    },
    /// An `instance` declaration whose own check failed — a superclass it cannot prove at
    /// its head. An error stands behind it, and a module emitted without it would be missing
    /// what its source declares.
    RejectedInstance { class: Name, span: NodeSpan },
    /// A reference that still asks for an instance: it names a class member or a constrained
    /// function, and `zelkova_compiler::ir::specialise` has not resolved it. Nothing is
    /// emitted for a name that has no function under its own name, so the module has to
    /// come out of that pass before it is emitted; `zelkova::compile_package` always runs it.
    Unspecialised {
        /// The declaration the reference was written in.
        declaration: Name,
        /// The name it asks an instance for.
        name: Name,
        span: NodeSpan,
    },
    /// A construct this backend does not emit: a name that did not resolve.
    Unsupported {
        construct: Construct,
        /// The declaration it was written in.
        declaration: Name,
        span: NodeSpan,
    },
    /// An error found while emitting a specialisation whose code was written in another module
    /// than the one emitted ([`ir::Specialisation::origin`]).
    ///
    /// [`ir::specialise`] places a copy in the module that uses it, and the copy keeps the
    /// spans of the module that wrote it, so a span of `error` is a place in `origin`'s
    /// source and not in this module's. [`emit`] wraps each error it finds in such a copy,
    /// and the wrapper takes over where the span is drawn: [`Error::labels`] draws
    /// `error`'s in [`file`](Self::InCopy::file), and in no file when there is none, which
    /// is a label left out and never one on the module being emitted.
    ///
    /// [`emit`] cannot fill `file`, since it is handed no file; it leaves `None`, and
    /// [`Error::in_origin_file`] is what the caller fills it with.
    InCopy {
        /// The module the copied code was written in.
        origin: ModuleName,
        /// The file `origin` was read from, once the caller has said which.
        file: Option<SourceFileId>,
        /// What was found in the copy.
        error: Box<Error>,
    },
}

impl Error {
    /// This error with the file of the module its span is in, which `file_of` finds from the
    /// module's name. Only an [`InCopy`](Error::InCopy) has one to give: every other error's
    /// span is a place in the module being emitted, whose file the caller already holds.
    pub fn in_origin_file(self, file_of: impl Fn(&ModuleName) -> Option<SourceFileId>) -> Error {
        match self {
            Error::InCopy { origin, error, .. } => Error::InCopy {
                file: file_of(&origin),
                origin,
                error,
            },
            other => other,
        }
    }
}

/// The expression forms [`Error::Unsupported`] names.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Construct {
    /// A name that did not resolve, or a constructor pattern that cannot be read as one:
    /// an [`ir::TypedTermKind::Hole`], or a pattern of a `case` or a parameter holding an
    /// [`ir::TermPatternKind::Hole`] at any depth. The error saying so stands behind it, so a module holding one
    /// never reaches emission through the driver; this keeps one that is handed to
    /// [`emit`] anyway from being emitted ([`DEC-23` decision
    /// 6](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-23.md#6--an-unresolved-name-inside-a-sound-body-is-a-typed-hole)).
    Hole,
}

impl Construct {
    fn describe(self) -> &'static str {
        match self {
            Construct::Hole => {
                "a name that did not resolve, or a constructor pattern that cannot be read"
            }
        }
    }
}

/// The part of a facade's result type that no predicate decides — see
/// [`Error::NoPredicate`].
#[derive(Debug, Clone, PartialEq)]
pub enum Unpredicated {
    /// A function type: `typeof v === "function"` decides that a value is *some*
    /// function, not the one declared.
    Function,
    /// A type variable, which excludes no value. Only a union's own variables are
    /// bound, each to the predicate of the type it is applied to.
    Variable(Name),
    /// A union no module of the build declares, so there are no constructors to read
    /// `$` against. [`Unions::of`] over every checked module leaves none.
    Undeclared(QualName),
}

impl Unpredicated {
    fn describe(&self) -> String {
        match self {
            Unpredicated::Function => {
                "a function type, which no predicate can tell apart from another".to_string()
            }
            Unpredicated::Variable(name) => format!(
                "the type variable `{}`, which excludes no value",
                name.as_str()
            ),
            Unpredicated::Undeclared(union) => format!(
                "`{}`, whose declaration is not part of this build",
                union.to_name().as_str()
            ),
        }
    }
}

impl PhaseError for Error {
    fn message(&self) -> String {
        match self {
            Error::MissingCompanion { module, target } => format!(
                "the facade `{}` has no companion for the `{}` target",
                module.as_str(),
                target
            ),
            Error::UnrewrittenCompanionImport {
                module,
                literal,
                target,
                expected,
            } => {
                let file = |root: &str, name: &Name| {
                    format!("{}/{}.mjs", root, name.as_str().replace('.', "/"))
                };
                format!(
                    "the test companion `{}` names `{}` as `{}`, which the build does not rewrite, so it cannot be loaded from the build; spell it `{}`",
                    file("tests", module),
                    file("src", target),
                    literal,
                    expected
                )
            }
            Error::NotAnEffect { name, .. } => format!(
                "`{}` is not marked `unsafe`, and its result is not `Task (Result Failure a)`, so no wrapper can be built for it",
                name.as_str()
            ),
            Error::NoSignature { name, .. } => format!(
                "the facade declaration `{}` has no type signature, so its boundary cannot be built",
                name.as_str()
            ),
            Error::Unchecked { name, .. } => format!(
                "`{}` cannot be compiled to JavaScript, because the type checker could not check it",
                name.as_str()
            ),
            Error::UncheckedDerivation {
                class,
                member,
                binding,
                ..
            } => format!(
                "the derivation of `{}` in the class `{}` cannot be compiled to JavaScript, because the type checker could not check its binding `{}`",
                member.as_str(),
                class.as_str(),
                binding.as_str()
            ),
            Error::RejectedInstance { class, .. } => format!(
                "an instance of `{}` cannot be compiled to JavaScript, because the type checker rejected it",
                class.as_str()
            ),
            Error::Unspecialised {
                declaration, name, ..
            } => format!(
                "`{}` cannot be compiled to JavaScript: it uses `{}`, which asks for an instance that was never chosen",
                declaration.as_str(),
                name.as_str()
            ),
            Error::NoPredicate {
                name,
                found,
                constructor,
                ..
            } => {
                let within = match constructor {
                    Some(constructor) => format!(
                        ", declared as an argument of the constructor `{}`",
                        constructor.to_name().as_str()
                    ),
                    None => String::new(),
                };
                format!(
                    "the value `{}`'s companion returns cannot be checked where it crosses into Zelkova: its type holds {}{}",
                    name.as_str(),
                    found.describe(),
                    within
                )
            }
            Error::Unsupported {
                construct,
                declaration,
                ..
            } => format!(
                "`{}` cannot be compiled to JavaScript yet: it uses {}",
                declaration.as_str(),
                construct.describe()
            ),
            Error::InCopy { error, .. } => error.message(),
        }
    }

    fn notes(&self) -> Vec<String> {
        match self {
            Error::InCopy { origin, error, .. } => {
                let mut notes = error.notes();
                notes.push(format!(
                    "this is a copy, made for the module that uses it, of code written in the module `{}` of the package `{}`",
                    origin.name().as_str(),
                    origin.package().as_str()
                ));
                notes
            }
            _ => Vec::new(),
        }
    }

    fn labels(&self) -> Vec<SpanLabel> {
        let (span, message) = match self {
            // The span is a place in the module the code was written in. Drawn on that
            // module's file when it is known, and not drawn when it is not: the module
            // being emitted is the one file it cannot be in.
            Error::InCopy { file, error, .. } => {
                return match file {
                    Some(file) => error
                        .labels()
                        .into_iter()
                        .map(|label| SpanLabel {
                            file: Some(*file),
                            ..label
                        })
                        .collect(),
                    None => Vec::new(),
                };
            }
            // No span exists for a `module foreign` line today — nothing in the parsed
            // or canonical AST carries the module header's position, only each
            // declaration's — so this names the facade and the target in `message()`
            // alone.
            Error::MissingCompanion { .. } | Error::UnrewrittenCompanionImport { .. } => {
                return Vec::new();
            }
            Error::NotAnEffect { span, .. } => (span, "not marked `unsafe`"),
            Error::NoSignature { span, .. } => (span, "this declaration"),
            Error::Unchecked { span, .. } => (span, "this declaration"),
            Error::UncheckedDerivation { span, .. } => (span, "this binding"),
            Error::RejectedInstance { span, .. } => (span, "this instance"),
            Error::Unspecialised { span, .. } => (span, "this use asks for an instance"),
            Error::NoPredicate { span, .. } => (span, "this signature"),
            Error::Unsupported { span, .. } => (span, "not supported by the JavaScript backend"),
        };

        match span.span() {
            Some(span) => vec![SpanLabel {
                span,
                message: message.to_owned(),
                primary: true,
                file: None,
            }],
            None => Vec::new(),
        }
    }
}

// ── Names ─────────────────────────────────────────────────────────────────────

/// The words a Zelkova name is renamed away from, because JavaScript does not accept
/// them as a binding's name in module code, or because a local binding of that name
/// would change what an unrelated expression emits as.
///
/// Every reserved word of ECMAScript — including the ones reserved only in strict
/// mode, which module code always is, and `await`, reserved in a module — plus `eval`
/// and `arguments`, which strict mode forbids binding. The Zelkova keywords among
/// them never reach here as a name; they are listed anyway, so that this is the
/// JavaScript list and not a guess at which part of it Zelkova can spell.
///
/// `undefined` is the one entry that is not a keyword: it is an ordinary global that a
/// local binding can shadow, and `undefined` is a legal Zelkova name. Every `()` this
/// module emits is the identifier `undefined`
/// ([*The unit value crosses as
/// `undefined`*](https://francois.monniot.eu/zelkova-lang/spec/interop.html#the-unit-value-crosses-as-undefined)), so
/// a Zelkova binding called `undefined` left unmangled would shadow the global and change
/// what every `()` in its scope reads as.
const RESERVED: &[&str] = &[
    "arguments",
    "await",
    "break",
    "case",
    "catch",
    "class",
    "const",
    "continue",
    "debugger",
    "default",
    "delete",
    "do",
    "else",
    "enum",
    "eval",
    "export",
    "extends",
    "false",
    "finally",
    "for",
    "function",
    "if",
    "implements",
    "import",
    "in",
    "instanceof",
    "interface",
    "let",
    "new",
    "null",
    "package",
    "private",
    "protected",
    "public",
    "return",
    "static",
    "super",
    "switch",
    "this",
    "throw",
    "true",
    "try",
    "typeof",
    "undefined",
    "var",
    "void",
    "while",
    "with",
    "yield",
];

/// The JavaScript name of a name the Zelkova source wrote: a declaration of this module,
/// a parameter, a name a `let` binds, or a name a pattern bound.
///
/// **The scheme.** A name in [`RESERVED`] gets a `$` prefix — `class` is `$class` — and
/// every other name is left as it is: `classy` is `classy`. A Zelkova identifier is
/// letters and digits as Unicode classifies them, and `_` — what JavaScript accepts in an
/// identifier too — and never contains a `$`. That is what makes the scheme unable to merge two names: a name left
/// alone has no `$`, a renamed one starts with the only `$` it has, and the prefix is
/// removed by reading past it.
///
/// Every other name an emitted module declares is the compiler's own, the emitter's or an
/// earlier phase's, and each is built
/// so that it cannot be one this function returns, nor one another item here returns:
///
/// - the runtime's helpers, `$curry`, `$abort`, `$effect`, `$isArrayOf`, `$listToArray` and
///   `$arrayToList`, the `$scrutinee` a `case` binds, the `$k` an effectful facade's `Task`
///   is handed, and the names a boundary
///   check binds — `$returned`, the value a companion handed back; `$thrown`, the value
///   a function's companion threw; `$argument0`, `$argument1`, … for a parameter whose lists
///   are converted, by its place; in a function emitted as a loop, `$next0`, `$next1`, …
///   ([`next_argument`]), one per parameter, and, when its body holds a lambda, `$loop0`,
///   `$loop1`, … ([`loop_parameter`]), one per parameter too; and, inside a union predicate or
///   conversion, `$v0`, `$v1`, … for the value and `$p0`, `$p1`, … for the predicates or the
///   conversions of the union's type variables; in a union conversion that is a loop,
///   `$root`, `$into`, `$field` and `$built`: a `$` and a word that is not in
///   [`RESERVED`], and no other `$`. The `$jump0`, `$jump1`, … of [`Emitter::jumping_let`] are
///   labels, which JavaScript keeps apart from every other name;
/// - a union predicate, [`predicate`]: `$is`, then the same segments as a hoisted
///   constructor's, so its second segment is a package — lowercase, where the second
///   segment of a hoisted constructor, even of a package named `is`, is a module's and
///   uppercase;
/// - a union conversion, [`conversion`]: `$send` or `$receive`, then the same segments, which
///   the same argument tells apart, and a number for each argument that holds a list;
/// - a value imported from another module, [`imported`]: it contains a `$`, does not
///   start with one, and its first segment — the package — is lowercase, where a module
///   segment is uppercase;
/// - a hoisted constructor, [`hoisted`]: a `$` followed by at least three more segments,
///   each separated from the next by a `$` — package, module segments, constructor;
/// - the facade's alias for its companion's export, [`companion_alias`]: `$companion$`
///   and the value's name, which holds no `$` — a `$`, a word not in [`RESERVED`], and
///   exactly one more `$`, so one segment fewer than any hoisted constructor;
/// - an instance's member, [`instance_member_name`]: `$instance$` and the segments of the
///   class, the head and the member. Its second segment is a package's, lowercase, where a
///   hoisted constructor's is a module's, uppercase, and no other name here starts `$instance`;
/// - a specialisation, [`specialisation_name`]: `$spec$`, a number and the declaration's name.
///   Its second segment is a number, which no module's name is, so it is not a hoisted
///   constructor, and it has more than one `$` after the first, so it is not a companion alias;
/// - the second name of a declaration a local hides, [`unhidden`]: `$top$` and the declaration's
///   name. It is a `$`, a word that is not in [`RESERVED`] and exactly one more `$`, as the
///   companion alias is, so the word tells them apart;
/// - a wildcard parameter, [`wildcard`]: `$_` and a number, and `_0`, `_1`, … are not in
///   [`RESERVED`];
/// - a parameter written as a pattern, [`ir::pattern_parameter`]: `$` and a number,
///   which this function leaves as it is, since nothing in [`RESERVED`] holds a `$`;
/// - the value a destructuring `let` binding takes apart, `$let1`, `$let2`, …: `$let` and a
///   number, which this function leaves as it is;
/// - a parameter of a declaration written as several clauses, which canonicalization names
///   `$clause$0`, `$clause$1`, …: `$clause$` and the parameter's position. It is a `$`, a
///   word that is not in [`RESERVED`] and exactly one more `$`, as the companion alias is, so
///   the word tells them apart, and this function leaves it as it is.
///
/// Two imports, or two hoisted constructors, are told apart by their segments: none of
/// them holds a `$`, so the segments come back out by splitting at it, and together
/// they are the declaration's full identity — package, module and name — which is
/// unique in a build.
fn mangle(name: &str) -> String {
    if RESERVED.contains(&name) {
        format!("${}", name)
    } else {
        name.to_string()
    }
}

/// The name of the `position`th parameter of a declaration, when the source wrote `_`
/// there: `$_0`, `$_1`, …. A lambda's one parameter is at position nought.
///
/// Nothing reads it; it exists because two parameters of one JavaScript function may not
/// share a name, and `f _ _` has two. See [`mangle`] for why it cannot meet another name.
fn wildcard(position: usize) -> String {
    format!("$_{}", position)
}

/// The JavaScript name of the `position`th parameter of a function, which the source calls
/// `name`: [`wildcard`]'s for a `_`, [`mangle`]'s for any other.
fn parameter_name(position: usize, name: &str) -> String {
    match name {
        "_" => wildcard(position),
        name => mangle(name),
    }
}

/// A package's name as the first segment of a local name: each `-` replaced by `_` —
/// `zelkova-core` is `zelkova_core`.
///
/// This is injective because a legal package name holds no `_`, and always a valid start
/// of a JavaScript identifier because a package name starts with a lowercase letter.
/// It is the package's own name and never its [namespace](zelkova_compiler::PackageName::namespace),
/// which is how one dependent spells the package rather than what the package is.
fn package_segment(package: &str) -> String {
    package.replace('-', "_")
}

/// The module-level constant a constructor of no arguments is hoisted to: `$`, then the
/// package declaring its union ([`package_segment`]), the segments of the module
/// declaring it and its own name, joined by `$` — `Test`'s `Red` in package `app` is
/// `$app$Test$Red`.
///
/// It is the same whether the module declaring the union hoists it or a module
/// mentioning it does.
fn hoisted(union: &QualName, constructor: &Name) -> String {
    format!(
        "${}${}${}",
        package_segment(union.package().as_str()),
        union.module_name().as_str().replace('.', "$"),
        constructor.as_str()
    )
}

/// The function deciding whether a value belongs to `union`: `$is`, then the package
/// declaring it ([`package_segment`]), its module's segments and its own name, joined by
/// `$` — `Maybe.Maybe` of `zelkova-core` is `$is$zelkova_core$Maybe$Maybe`.
///
/// Emitted by the facade whose boundary check calls it, never exported: two facades
/// checking one union each hold their own copy, as two importers of a constructor each
/// hoist their own constant.
fn predicate(union: &QualName) -> String {
    format!(
        "$is${}${}${}",
        package_segment(union.package().as_str()),
        union.module_name().as_str().replace('.', "$"),
        union.unqualified_name().as_str()
    )
}

/// The function converting the lists in a value of `union` ([`Conversions::union`]):
/// `$send$` or `$receive$`, then the segments [`predicate`] gives the union, then the place of
/// each of the union's arguments that holds a list, all joined by `$` — `Result.Result` of
/// `zelkova-core`, whose second argument holds one, is `$send$zelkova_core$Result$Result$1`.
///
/// One union is converted differently as its arguments hold a list or not, so the places are
/// part of the name. A place is a number, which no segment of a union's name is.
fn conversion(direction: Direction, union: &QualName, holding: &[bool]) -> String {
    let places: String = holding
        .iter()
        .enumerate()
        .filter(|(_, holds)| **holds)
        .map(|(place, _)| format!("${}", place))
        .collect();
    format!(
        "{}{}${}${}{}",
        direction.prefix(),
        package_segment(union.package().as_str()),
        union.module_name().as_str().replace('.', "$"),
        union.unqualified_name().as_str(),
        places
    )
}

/// The local name a value another module declares is imported under: the package
/// declaring it ([`package_segment`]), the module's segments and the value's name,
/// joined by `$` — `Maybe.withDefault` is `zelkova_core$Maybe$withDefault`.
///
/// A value is never imported under its own name, because this module may declare the
/// same name itself; and never under its module's name alone, because two packages may
/// each declare a module of that name, and this module may import both.
fn imported(package: &str, module: &str, name: &str) -> String {
    format!(
        "{}${}${}",
        package_segment(package),
        module.replace('.', "$"),
        name
    )
}

/// The local name an export `name` of `module`, a module of `package`, is imported under:
/// [`imported`]'s, except for the function of an instance's member, which is imported under
/// the name it is exported as. That name is built from the whole identity of the member
/// ([`instance_member_name`]) and so is already unique in every module that imports it, where
/// [`imported`] would only make it longer.
fn import_alias(package: &str, module: &str, name: &str) -> String {
    if name.starts_with(INSTANCE_PREFIX) {
        name.to_string()
    } else {
        imported(package, module, name)
    }
}

/// The local name a facade imports its companion's export `name` under:
/// `$companion$<name>`.
fn companion_alias(name: &str) -> String {
    format!("$companion${}", name)
}

/// How the name of an instance's member begins.
const INSTANCE_PREFIX: &str = "$instance$";

/// The name an instance's member is emitted under, and exported and imported by: `$instance$`,
/// then the class — its package ([`package_segment`]), its module's segments and its own
/// name — then the head, then the member's own name, all joined by `$`.
///
/// The head is the name at the front of the instance's head: a declared type is written like
/// a class, package first, and a tuple of two, a tuple of three and `()` are `tuple2`,
/// `tuple3` and `unit`. `Basics.Eq` at `app`'s `App.Colour` is
/// `$instance$zelkova_core$Basics$Eq$app$App$Colour$eq`.
///
/// An instance is identified by its class and its head's name, and a class by its package,
/// module and name, so two members that get one name are one member. It is built so that no
/// other name an emitted module declares can be it, whatever a source file spells: it starts
/// with `$instance$`, which is `$` and a word in no reserved list followed by a segment that
/// no hoisted constructor, union predicate or companion alias has second — a package segment
/// is lowercase, and a hoisted constructor's second is a module's, uppercase — and no
/// Zelkova name holds a `$`. [`imported`] gives it a second `$` in a row, which no other
/// import has.
fn instance_member_name(class: &QualName, head: &HeadName, member: &Name) -> String {
    let head = match head {
        HeadName::Type(name) => format!(
            "{}${}${}",
            package_segment(name.package().as_str()),
            name.module_name().as_str().replace('.', "$"),
            name.unqualified_name().as_str()
        ),
        HeadName::TwoTuple => "tuple2".to_string(),
        HeadName::ThreeTuple => "tuple3".to_string(),
        HeadName::Unit => "unit".to_string(),
    };

    format!(
        "{}{}${}${}${}${}",
        INSTANCE_PREFIX,
        package_segment(class.package().as_str()),
        class.module_name().as_str().replace('.', "$"),
        class.unqualified_name().as_str(),
        head,
        member.as_str()
    )
}

/// The name this module's `index`th specialisation is emitted under: `$spec$`, its place in
/// [`ir::Module::specialisations`], and the declaration's own name — `$spec$0$min`.
///
/// Every specialisation is in the module that uses it, so the place is what tells two copies
/// of one declaration apart. A `$`, the word `spec`, and a number, where a hoisted
/// constructor's second segment is a module's and no number is one, make it a name no other
/// item here can be.
fn specialisation_name(index: usize, declaration: &Name) -> String {
    format!("$spec${}${}", index, declaration.as_str())
}

/// The second name of the declaration `name` of this module, which a reference inside a local
/// of the same name reads it by: `$top$plus`. It is built from the source's name and not from
/// [`mangle`]'s, so `new` is `$top$new`. See [`mangle`] for why it cannot meet another name.
fn unhidden(name: &Name) -> String {
    format!("$top${}", name.as_str())
}

/// The name of the field a constructor's argument at `index` is stored in: `a`, `b`, …
/// `z`, then `aa`, `ab`, … — the spreadsheet column sequence, which carries on the
/// published `a`, `b`, `c` past the alphabet without two indices sharing a name.
fn field(index: usize) -> String {
    let mut letters = Vec::new();
    let mut remaining = index + 1;

    while remaining > 0 {
        remaining -= 1;
        letters.push((b'a' + (remaining % 26) as u8) as char);
        remaining /= 26;
    }

    letters.iter().rev().collect()
}

/// Whether `label` can be written as a bare property name, in `r.label` and `{label: …}`:
/// ASCII letters, digits and `_`, starting with a letter or `_`, and not `__proto__`.
///
/// A reserved word passes — `r.new` and `{new: 1n}` are legal ECMAScript — and so does a
/// name every object inherits, `constructor` or `toString`: written as a property of a
/// record it is that record's own, and a record never renames a label the way [`mangle`]
/// renames a binding. A label of any other character is written as a string literal rather
/// than trusting what a Zelkova identifier may hold to be what ECMAScript's identifiers
/// do. `__proto__` is the one name that is bare-legal and still wrong in an object literal,
/// where `{__proto__: v}` sets the object's prototype instead of a property: it is
/// written `["__proto__"]: v` — no Zelkova label can be spelled that way, since an
/// identifier starts with a letter, and nothing here relies on that.
fn is_bare_property(label: &str) -> bool {
    let mut chars = label.chars();
    chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
        && label != "__proto__"
}

/// How a record's field named `label` is read off an expression: `.label`, or
/// `["label"]` where [`is_bare_property`] says the label cannot be written bare.
fn property(label: &str) -> String {
    if is_bare_property(label) {
        format!(".{}", label)
    } else {
        format!("[{}]", string_literal(label))
    }
}

/// How a record's field named `label` is written in an object literal, ahead of the
/// `:`: the label itself, a string literal where [`is_bare_property`] says it cannot be
/// bare, and a computed key for `__proto__`, which only a computed key makes an own
/// property.
fn key(label: &str) -> String {
    if is_bare_property(label) {
        label.to_string()
    } else if label == "__proto__" {
        format!("[{}]", string_literal(label))
    } else {
        string_literal(label)
    }
}

// ── Paths ─────────────────────────────────────────────────────────────────────
//
// The output of a build is one tree, `build/out/js/` beside the root package's manifest
// ([`DEC-18` decision 5](https://github.com/fmonniot/zelkova-lang/blob/main/docs/decisions/dec-18.md#5--output-is-written-per-package-beside-the-root-manifest)):
//
// ```text
// build/out/js/
//   zelkova.mjs                      the runtime, RUNTIME_FILE
//   main.mjs                         the entry point `zelkova run` adds, zelkova::program_runner::MAIN_FILE
//   zelkova-core/                    one directory per package of the build
//     Maybe.mjs                      one file per module, module_file
//     Js/Basics.mjs                  a facade's module, like any other
//     Js/Basics.companion.mjs        that facade's companion, companion_file
// ```
//
// The functions below are the only places a path into that tree is built, and the
// specifiers are built from the same shape, so what is written and what is imported
// cannot disagree. `compile_package` writes the tree.

/// The runtime's file name, at the root of `build/out/js/`, above every package's directory.
pub const RUNTIME_FILE: &str = "zelkova.mjs";

/// The runtime module's text, the one file of the output that is not generated.
///
/// It is embedded in the compiler binary when the compiler is built, from
/// `runtime/js/zelkova.mjs` in the compiler's own tree, and written out from here. A
/// compiler that looked for that file at run time would have to find its own source
/// tree — relative to the binary, the working directory or an environment variable —
/// and every one of those is wrong for a binary run from anywhere else. Embedding it
/// leaves nothing to look up and no way to fail but writing, and a compiler always
/// writes the runtime it was built with.
pub const RUNTIME: &str = include_str!("../../../runtime/js/zelkova.mjs");

/// How many directories below its package's output directory the emitted file for
/// `module` sits: one per segment of its name but the last.
fn depth(module: &Name) -> usize {
    module.as_str().split('.').count() - 1
}

/// Where the module named `module` is written, relative to its package's directory:
/// one directory per segment of its name but the last — `Js.Basics` is
/// `Js/Basics.mjs`.
///
/// This is the module's name **within its own package**, never the namespace a
/// dependent reaches it by, so each package's modules have one path whichever package
/// imports them.
pub fn module_file(module: &Name) -> PathBuf {
    let mut path: PathBuf = module.as_str().split('.').collect();
    path.set_extension("mjs");
    path
}

/// Where the companion of the facade named `module` is written, relative to its
/// package's directory: beside the facade's own module, named after it with
/// `.companion.mjs` — `Js.Basics`'s is `Js/Basics.companion.mjs`.
///
/// It cannot keep the name it has beside the `.zel` source, `Basics.mjs`, because that
/// is the facade's own [`module_file`]. It is the companion that is renamed rather than
/// the facade, because the facade's path is the one every importer builds from a module
/// name. No module's file can be called this: a segment of a module name holds no `.`,
/// so no [`module_file`] has two in its file name.
///
/// The companion is copied byte for byte, so one that imports a sibling `.mjs` by a
/// relative specifier finds the emitted module of that name there, not the sibling it
/// was written beside. The one import a build rewrites is a test companion's of the
/// companion it checks ([`test_companion_import`]).
pub fn companion_file(module: &Name) -> PathBuf {
    let mut path = module_file(module);
    path.set_extension("companion.mjs");
    path
}

/// The specifier the module `from` imports the module named `to`, declared by
/// `package`, by.
///
/// Within one package it is a path inside that package's directory. Across a package
/// boundary it climbs out of `from`'s package to `build/out/js/` and into `package`'s
/// sibling directory — which is why every package of the build has its own directory
/// rather than the whole build sharing one tree.
fn module_specifier(from: &ModuleName, package: &str, to: &Name) -> String {
    let to_path = to.as_str().replace('.', "/");

    if from.package().as_str() == package {
        let up = match depth(from.name()) {
            0 => "./".to_string(),
            depth => "../".repeat(depth),
        };
        format!("{}{}.mjs", up, to_path)
    } else {
        format!(
            "{}{}/{}.mjs",
            "../".repeat(depth(from.name()) + 1),
            package,
            to_path
        )
    }
}

/// The specifier the module named `from` imports the runtime by: [`RUNTIME_FILE`] at
/// the root of `build/out/js/`, one level above `from`'s package directory.
fn runtime_specifier(from: &Name) -> String {
    format!("{}{}", "../".repeat(depth(from) + 1), RUNTIME_FILE)
}

/// The specifier a facade named `module` imports its own companion by: its
/// [`companion_file`], which sits in the same directory — `Js.Basics` imports
/// `./Basics.companion.mjs`.
fn companion_specifier(module: &Name) -> String {
    let file = companion_file(module);
    let name = file
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default();
    format!("./{}", name)
}

/// How the companion of the test facade `checks`, a module of a package's `tests/` root,
/// imports the companion of the facade `target`, a module of the same package's `src/`
/// root: the specifier it spells in its source, then the one that replaces it in the
/// build.
///
/// A test companion imports the companion it checks by the relative path between the two
/// files as they sit in the package's source
/// ([*Testing a companion*](https://francois.monniot.eu/zelkova-lang/spec/interop.html#testing-a-companion)): climb
/// out of `tests/` to the package's root, then down into `src/` — from
/// `tests/Js/BasicsChecks.mjs`, `Js.Basics`'s is `../../src/Js/Basics.mjs`. The build
/// holds both roots' modules in one package directory and renames each companion
/// ([`companion_file`]), so that path reaches nothing there. What does is the path from
/// `checks`' [`companion_file`] to `target`'s, climbing to the package's directory and
/// down again — `../Js/Basics.companion.mjs` — which is the companion the build wrote
/// for `target`, the one the facade `target` calls.
///
/// Only the shortest spelling is produced: a specifier that reaches the same file by a
/// longer path, `./../../src/Js/Basics.mjs`, is not this one, and
/// [`unrewritten_test_companion_imports`] reports it.
pub fn test_companion_import(checks: &Name, target: &Name) -> (String, String) {
    let target_path = target.as_str().replace('.', "/");
    let source = format!("{}src/{}.mjs", "../".repeat(depth(checks) + 1), target_path);
    let build = match depth(checks) {
        0 => format!("./{}.companion.mjs", target_path),
        depth => format!("{}{}.companion.mjs", "../".repeat(depth), target_path),
    };
    (source, build)
}

/// Every string literal of `text`, the companion of the test facade `checks`, that
/// reaches the companion of one of `targets` — facades of the same package's `src/` — by a
/// path other than the one [`test_companion_import`] gives, as an
/// [`Error::UnrewrittenCompanionImport`] each, in the order they first appear.
///
/// [`rewrite_imports`] replaces only the exact spelling, so a literal that reaches the
/// same file another way — `./../../src/Js/Basics.mjs` for `../../src/Js/Basics.mjs` — is
/// copied as written and fails when the build's file is loaded. A literal is read as a
/// path from the directory `checks`' companion sits in beside the source, and resolved
/// lexically: `.` and `..` segments are folded, nothing is looked up on disk.
///
/// The text is not parsed, for the reason [`rewrite_imports`] gives, so this reads a
/// literal in a comment or in an unrelated string as it reads one in an `import`. A
/// literal runs from a `'` or `"` to the next of the same quote on the same line, a
/// backslash escaping the character after it. It is not told where a comment begins, so an
/// apostrophe in one, as in `// it's './../../src/Js/Basics.mjs'`, pairs with the next
/// quote of its line and leaves the real literal unpaired: the check can miss a literal,
/// and a missed import fails later, when the build's file is loaded.
pub fn unrewritten_test_companion_imports(
    text: &str,
    checks: &Name,
    targets: &[&Name],
) -> Vec<Error> {
    // The directory `checks`' companion sits in, from the package's root: `tests/`, and
    // the segments of its module name but the last.
    let mut directory = vec!["tests"];
    let segments: Vec<&str> = checks.as_str().split('.').collect();
    directory.extend(&segments[..segments.len().saturating_sub(1)]);

    let mut errors: Vec<Error> = Vec::new();
    let mut seen: Vec<&str> = Vec::new();
    for literal in string_literals(text) {
        if seen.contains(&literal) {
            continue;
        }
        seen.push(literal);

        let Some(target) = resolves_to_source_companion(literal, &directory) else {
            continue;
        };
        let Some(target) = targets.iter().find(|name| name.as_str() == target) else {
            continue;
        };
        let (expected, _) = test_companion_import(checks, target);
        if literal != expected {
            errors.push(Error::UnrewrittenCompanionImport {
                module: checks.clone(),
                literal: literal.to_string(),
                target: (*target).clone(),
                expected,
            });
        }
    }
    errors
}

/// The contents of each `'…'` or `"…"` literal of `text`, in order. A backslash escapes
/// the character after it, so an escaped quote does not close a literal. One with no
/// closing quote on its line is not a literal, and the scan resumes after its opening
/// quote.
fn string_literals(text: &str) -> Vec<&str> {
    let mut literals = Vec::new();
    let mut rest = text;
    while let Some(open) = rest.find(['\'', '"']) {
        let quote = rest[open..].chars().next().unwrap_or('"');
        let after = &rest[open + 1..];
        let mut close = None;
        let mut chars = after.char_indices();
        while let Some((index, c)) = chars.next() {
            if c == '\n' {
                break;
            }
            if c == '\\' {
                chars.next();
            } else if c == quote {
                close = Some(index);
                break;
            }
        }
        match close {
            Some(close) => {
                literals.push(&after[..close]);
                rest = &after[close + 1..];
            }
            None => rest = after,
        }
    }
    literals
}

/// The name of the module whose companion `literal` reaches, read as a path from
/// `directory` — a path from the package's root, `tests/Js` — when it is a relative path
/// to a `.mjs` file under `src/`; `None` for anything else, a path that climbs out of the
/// package included.
fn resolves_to_source_companion(literal: &str, directory: &[&str]) -> Option<String> {
    if !(literal.starts_with("./") || literal.starts_with("../")) {
        return None;
    }
    let mut path: Vec<&str> = directory.to_vec();
    for segment in literal.split('/') {
        match segment {
            "" | "." => {}
            ".." => {
                path.pop()?;
            }
            segment => path.push(segment),
        }
    }
    let (first, rest) = path.split_first()?;
    let (file, directories) = rest.split_last()?;
    if *first != "src" {
        return None;
    }
    let stem = file.strip_suffix(".mjs")?;
    let mut name = directories.join(".");
    if !name.is_empty() {
        name.push('.');
    }
    name.push_str(stem);
    Some(name)
}

/// `text` with every string literal spelling one of `imports`' first specifiers replaced
/// by the same literal spelling its second, with the quote it was written with.
///
/// Only a literal delimited by `'` or `"` and holding exactly that specifier is replaced —
/// a template literal, or the specifier as part of a longer string, is left as it is. The
/// text is not parsed, so a literal inside a comment is replaced along with the ones in
/// `import` declarations: a comment holding the exact quoted path to a companion under
/// test is the only thing that changes that should not.
pub fn rewrite_imports(text: &str, imports: &[(String, String)]) -> String {
    let mut text = text.to_string();
    for (from, to) in imports {
        for quote in ['\'', '"'] {
            text = text.replace(
                &format!("{quote}{from}{quote}"),
                &format!("{quote}{to}{quote}"),
            );
        }
    }
    text
}

// ── Literals ──────────────────────────────────────────────────────────────────

/// A JavaScript string literal holding `c` and nothing else.
fn char_literal(c: char) -> String {
    format!("\"{}\"", escaped(c))
}

/// A JavaScript string literal holding `text`, each character escaped as
/// [`char_literal`] escapes it.
fn string_literal(text: &str) -> String {
    format!("\"{}\"", text.chars().map(escaped).collect::<String>())
}

/// `c` as it is written inside a JavaScript string literal.
fn escaped(c: char) -> String {
    match c {
        '"' => "\\\"".to_string(),
        '\\' => "\\\\".to_string(),
        '\n' => "\\n".to_string(),
        '\r' => "\\r".to_string(),
        '\t' => "\\t".to_string(),
        // Control characters, and the two line terminators JavaScript source treats
        // specially, as escapes rather than raw.
        c if c.is_control() || c == '\u{2028}' || c == '\u{2029}' => {
            format!("\\u{{{:x}}}", c as u32)
        }
        c => c.to_string(),
    }
}

/// A JavaScript number literal for `f`.
///
/// `{:?}` is Rust's shortest representation that reads back as the same `f64`, and
/// every finite one it writes — `1.0`, `0.1`, `1e300` — is also a JavaScript number
/// literal of that value. No literal a source can write is infinite or `NaN`; they are
/// covered so that nothing here can write something that is not JavaScript.
fn float_literal(f: f64) -> String {
    if f.is_nan() {
        "NaN".to_string()
    } else if f == f64::INFINITY {
        "Infinity".to_string()
    } else if f == f64::NEG_INFINITY {
        "-Infinity".to_string()
    } else {
        format!("{:?}", f)
    }
}

// ── Emitting a module ─────────────────────────────────────────────────────────

/// The JavaScript text of `module`, or every reason it cannot be emitted.
///
/// `has_companion` is irrelevant to any module but a `module foreign` facade, for which
/// it says whether a JavaScript companion sits beside it for the target being built.
/// [`emit`] has no path of its own to check that with — the caller does, since only it
/// knows where `module`'s source came from — so a facade with no companion is
/// [`Error::MissingCompanion`] rather than something this function discovers.
///
/// `unions` is where a facade's boundary checks read each union they reach off its
/// declaration; see [`Unions`]. A module that is not a facade reads nothing from it.
///
/// `module` has to have been through [`ir::specialise`] along with the rest of its build, or
/// hold no name that asks for an instance: a reference that still does is
/// [`Error::Unspecialised`]. The pass is what gives it the specialisations and the instance
/// bindings this function emits.
///
/// See this module's documentation for the shape of the text.
pub fn emit(
    module: &CheckedModule,
    has_companion: bool,
    unions: &Unions,
) -> Result<String, Vec<Error>> {
    let ir = &module.ir;

    if ir.foreign && !has_companion {
        return Err(vec![Error::MissingCompanion {
            module: ir.name.name().clone(),
            target: "javascript",
        }]);
    }

    let mut errors: Vec<Error> = ir
        .unchecked
        .iter()
        .map(|unchecked| Error::Unchecked {
            name: unchecked.name.clone(),
            // What parsed of the declaration is underlined when anything did, so a
            // declaration with an annotation and a failed binding is underlined at the
            // annotation, not at the binding the syntax error is about. A declaration
            // nothing of which parsed has no span of its own: point at the first chunk
            // that would have declared it.
            span: match unchecked.failed_chunks.first() {
                Some(chunk) if unchecked.spans.runs().is_empty() => *chunk,
                _ => unchecked.spans.first(),
            },
        })
        .collect();

    errors.extend(
        ir.unchecked_derivations
            .iter()
            .map(|unchecked| Error::UncheckedDerivation {
                class: unchecked.class.clone(),
                member: unchecked.member.clone(),
                binding: unchecked.binding.name.clone(),
                span: unchecked.binding.spans.first(),
            }),
    );

    // An instance that did not check is missing a binding its source declares, or the
    // instance itself; either way a module emitted without it would not be what was written.
    for instance in &ir.instances {
        if instance.rejected {
            errors.push(Error::RejectedInstance {
                class: instance.class.unqualified_name(),
                span: instance.span,
            });
        }
        errors.extend(instance.unchecked.iter().map(|unchecked| Error::Unchecked {
            name: unchecked.name.clone(),
            span: unchecked.spans.first(),
        }));
    }

    let mut emitter = Emitter {
        arities: ir
            .declarations
            .iter()
            .map(|declaration| (declaration.name.clone(), declaration.arity))
            .collect(),
        specialisations: ir
            .specialisations
            .iter()
            .enumerate()
            .map(|(index, specialisation)| {
                (
                    specialisation_name(index, &specialisation.declaration.name),
                    specialisation.declaration.arity,
                )
            })
            .collect(),
        runtime: BTreeSet::new(),
        imports: BTreeMap::new(),
        module: ir.name.clone(),
        imported_constructors: BTreeMap::new(),
        errors,
        declaration: None,
        loop_parameters: 0,
        loop_function: None,
        labels: Vec::new(),
        read: BTreeSet::new(),
        locals: HashMap::new(),
        hidden: BTreeSet::new(),
    };

    let mut functions = Vec::new();
    let mut constants: HashMap<Item, String> = HashMap::new();
    let mut companion_imports: Vec<String> = Vec::new();
    let mut predicates = Predicates {
        unions,
        functions: BTreeMap::new(),
        runtime: BTreeSet::new(),
    };
    let mut conversions = Conversions {
        unions,
        functions: BTreeMap::new(),
        runtime: BTreeSet::new(),
        known: HashMap::new(),
    };

    for (index, declaration) in ir.declarations.iter().enumerate() {
        emitter.declaration = Some(declaration.name.clone());

        if ir.foreign {
            emitter.facade_declaration(
                &module.canonical,
                index,
                declaration,
                &mut predicates,
                &mut conversions,
                &mut functions,
                &mut constants,
                &mut companion_imports,
            );
            continue;
        }

        // Every declaration of a module that is not a facade has a body; one without
        // would be a facade signature, handled above.
        let Some(body) = &declaration.body else {
            continue;
        };

        // A constrained declaration has no function under its own name: each module that
        // uses it holds a specialisation, which is what is emitted.
        if !declaration.context.is_empty() {
            continue;
        }

        emitter.binding(
            Item::Declaration(index),
            &mangle(declaration.name.as_str()),
            body,
            &mut functions,
            &mut constants,
        );
    }

    // An instance's members are ordinary declarations of this module, emitted once under a
    // name of their own. One of an instance with a context is a constrained function, and
    // is emitted where it is specialised.
    for (instance_index, instance) in ir.instances.iter().enumerate() {
        if instance.rejected || !instance.context.is_empty() {
            continue;
        }

        for (member_index, member) in instance.members.iter().enumerate() {
            let Some(body) = &member.body else {
                continue;
            };
            if !member.context.is_empty() {
                continue;
            }

            emitter.declaration = Some(member.name.clone());
            emitter.binding(
                Item::InstanceMember {
                    instance: instance_index,
                    member: member_index,
                },
                &instance_member_name(&instance.class, &instance.head_name, &member.name),
                body,
                &mut functions,
                &mut constants,
            );
        }
    }

    for (index, specialisation) in ir.specialisations.iter().enumerate() {
        let declaration = &specialisation.declaration;
        let Some(body) = &declaration.body else {
            continue;
        };

        emitter.declaration = Some(declaration.name.clone());
        let found = emitter.errors.len();
        emitter.binding(
            Item::Specialisation(index),
            &specialisation_name(index, &declaration.name),
            body,
            &mut functions,
            &mut constants,
        );

        // The copy's spans are the ones of the module that wrote it, so what was found in it
        // is not about this module's text unless the two are one module.
        if specialisation.origin != ir.name {
            for error in &mut emitter.errors[found..] {
                *error = Error::InCopy {
                    origin: specialisation.origin.clone(),
                    file: None,
                    error: Box::new(error.clone()),
                };
            }
        }
    }

    if !emitter.errors.is_empty() {
        return Err(emitter.errors);
    }

    emitter.runtime.extend(predicates.runtime);
    emitter.runtime.extend(conversions.runtime);

    // The union predicates and conversions a facade's forwarding code calls go ahead of
    // every other function, each in name order — a function declaration is hoisted, so the
    // order is for the reader.
    let functions: Vec<String> = predicates
        .functions
        .into_values()
        .chain(conversions.functions.into_values())
        .chain(functions)
        .collect();

    // The second names of the declarations a local hides: a function's ahead of every
    // parameterless binding, and a binding's own with it, so that whatever is initialised after
    // the binding can read either.
    let mut ordered = Vec::new();
    for (index, declaration) in ir.declarations.iter().enumerate() {
        if !emitter.hidden.contains(&declaration.name) {
            continue;
        }
        let second = format!(
            "const {} = {};",
            unhidden(&declaration.name),
            mangle(declaration.name.as_str())
        );
        match constants.get_mut(&Item::Declaration(index)) {
            Some(constant) => {
                constant.push('\n');
                constant.push_str(&second);
            }
            None => ordered.push(second),
        }
    }

    // The parameterless bindings, in the order they have to be initialised. Every one
    // of them is in that order; a binding that somehow was not would still be emitted,
    // after the rest and in the order the module holds them, rather than lost.
    for item in ir::initialisation_items(ir) {
        if let Some(constant) = constants.remove(&item) {
            ordered.push(constant);
        }
    }
    let mut leftover: Vec<(Item, String)> = constants.into_iter().collect();
    leftover.sort_by_key(|(item, _)| *item);
    ordered.extend(leftover.into_iter().map(|(_, constant)| constant));

    let mut hoisted = hoisted_constructors(ir);
    hoisted.extend(
        emitter
            .imported_constructors
            .iter()
            .map(|(local, name)| format!("const {} = {{$: \"{}\"}};", local, name.as_str())),
    );

    let mut sections: Vec<String> = Vec::new();

    let mut imports = Vec::new();
    if !emitter.runtime.is_empty() {
        let helpers: Vec<&str> = emitter.runtime.iter().copied().collect();
        imports.push(format!(
            "import {{ {} }} from \"{}\";",
            helpers.join(", "),
            runtime_specifier(ir.name.name())
        ));
    }
    if !companion_imports.is_empty() {
        imports.push(format!(
            "import {{ {} }} from \"{}\";",
            companion_imports.join(", "),
            companion_specifier(ir.name.name())
        ));
    }
    for ((package, from), names) in &emitter.imports {
        let specifiers: Vec<String> = names
            .iter()
            .map(|name| match import_alias(package, from, name) {
                local if &local == name => local,
                local => format!("{} as {}", name, local),
            })
            .collect();
        imports.push(format!(
            "import {{ {} }} from \"{}\";",
            specifiers.join(", "),
            module_specifier(&ir.name, package, &Name::new(from.as_str()))
        ));
    }

    for section in [imports, hoisted, ordered_functions(functions), ordered] {
        if !section.is_empty() {
            sections.push(section.join("\n"));
        }
    }

    let exports = exports(module);
    if !exports.is_empty() {
        sections.push(format!("export {{ {} }};", exports.join(", ")));
    }

    let mut text = sections.join("\n\n");
    text.push('\n');
    Ok(text)
}

/// Functions are separated from each other by a blank line, which joining the section
/// with one more newline gives.
fn ordered_functions(functions: Vec<String>) -> Vec<String> {
    functions
        .into_iter()
        .enumerate()
        .map(|(index, function)| {
            if index == 0 {
                function
            } else {
                format!("\n{}", function)
            }
        })
        .collect()
}

/// One `const` per constructor of no arguments the module declares, unions in the IR's
/// name order and each union's constructors in declaration order.
///
/// `Bool`'s two are not among them: they are `true` and `false`.
fn hoisted_constructors(ir: &ir::Module) -> Vec<String> {
    ir.unions
        .iter()
        .filter(|union| !scalars::BOOL.declares(&union.name))
        .flat_map(|union| {
            union
                .variants
                .iter()
                .filter(|variant| variant.arity == 0)
                .map(move |variant| {
                    format!(
                        "const {} = {{$: \"{}\"}};",
                        hoisted(&union.name, &variant.name),
                        variant.name.as_str()
                    )
                })
        })
        .collect()
}

/// The export specifiers of `module`, in two runs, each in name order: the values it has to
/// export, then the functions of its instances.
///
/// The values are what the `exposing` header names — a value, or the function an exposed
/// operator stands for — and what a copy of its code placed in another module names beside
/// them ([`ir::mentioned_by_copies`]). The header is a rule about what another module's
/// source may write, canonicalization holds every module to it whatever this lists, and a
/// copy is code the compiler wrote: it can name a value the header leaves out, and the
/// module it is in imports that value from here. A constrained declaration has no function
/// under its own name and is never exported, whatever the header says.
///
/// Each is exported under its Zelkova name, so a renamed one reads `$class as class` — an
/// export's name may be a reserved word where a binding's may not. An instance's function is
/// exported under the name it is emitted as ([`instance_member_name`]), which is built so
/// that no Zelkova name can be it.
fn exports(module: &CheckedModule) -> Vec<String> {
    let exposed = |name: &Name| match &module.canonical.exports {
        Exports::Everything => true,
        Exports::Specifics(specifics) => {
            specifics.get(name) == Some(&ExportType::Value)
                || specifics.iter().any(|(symbol, kind)| {
                    *kind == ExportType::Infix
                        && module
                            .canonical
                            .infixes
                            .get(symbol)
                            .is_some_and(|infix| &infix.function_name == name)
                })
        }
    };
    let mentioned: BTreeSet<Name> = ir::mentioned_by_copies(&module.ir).into_iter().collect();

    let mut values: Vec<String> = module
        .ir
        .declarations
        .iter()
        .filter(|declaration| declaration.context.is_empty())
        .filter(|declaration| exposed(&declaration.name) || mentioned.contains(&declaration.name))
        .map(|declaration| {
            let local = mangle(declaration.name.as_str());
            if local == declaration.name.as_str() {
                local
            } else {
                format!("{} as {}", local, declaration.name.as_str())
            }
        })
        .collect();

    let mut instances: Vec<String> = module
        .ir
        .instances
        .iter()
        .filter(|instance| !instance.rejected && instance.context.is_empty())
        .flat_map(|instance| {
            instance.members.iter().map(move |member| {
                instance_member_name(&instance.class, &instance.head_name, &member.name)
            })
        })
        .collect();
    instances.sort();

    values.extend(instances);
    values
}

// ── The boundary check ────────────────────────────────────────────────────────

/// Every union a build declares, by its qualified name, as its declaring module
/// canonicalized it: what a facade's boundary check reads a union's constructors, and
/// the type each declares for each of its arguments, off.
///
/// It is built from the checked modules themselves, never from an [`Interface`](zelkova_compiler::Interface):
/// an interface exposing a type without its constructors hands over none of them, and
/// the predicate of such a type still reads `$` against every constructor its
/// declaration has.
#[derive(Debug, Default)]
pub struct Unions(HashMap<QualName, canonical::UnionType>);

impl Unions {
    /// Whether `union` is the list a facade hands over as an array
    /// ([*A list*](self#a-list)): [`scalars::LIST`]'s declaration, known by its qualified
    /// name, and declared `Nil | Cons a (List a)`, which is what the runtime's
    /// `$listToArray` and `$arrayToList` read and build. A `zelkova-core` fork whose `List`
    /// declares anything else has an ordinary union there.
    fn is_list(&self, union: &QualName) -> bool {
        if !scalars::LIST.declares(union) {
            return false;
        }
        let Some(declaration) = self.0.get(union) else {
            return false;
        };
        let [variable] = declaration.variables.as_slice() else {
            return false;
        };
        let element = canonical::Type::Variable(variable.clone());
        let rest = canonical::Type::Type(union.clone(), vec![element.clone()]);

        declaration.variants.len() == 2
            && declaration.variants.iter().all(|constructor| {
                match (
                    constructor.name.as_str(),
                    constructor.type_parameters.as_slice(),
                ) {
                    (scalars::NIL, []) => true,
                    (scalars::CONS, [first, second]) => *first == element && *second == rest,
                    _ => false,
                }
            })
    }

    /// Every union declared by one of `modules`. `compile_package` passes every module
    /// of the build, so each union a facade can name is one of them.
    pub fn of<'a>(modules: impl IntoIterator<Item = &'a CheckedModule>) -> Unions {
        let mut unions = HashMap::new();
        for module in modules {
            for (name, union) in &module.canonical.types {
                unions.insert(module.canonical.name.qualify_name(name), union.clone());
            }
        }
        Unions(unions)
    }
}

/// Why no predicate could be built: what was found, and the innermost constructor whose
/// declared argument held it, if it was inside one. Boxed, since it is the error half of
/// every `Result` the predicate builders return and is much larger than the text half.
type NoPredicate = Box<(Unpredicated, Option<QualName>)>;

/// The union predicates one facade's boundary checks call, built as the checks need
/// them.
struct Predicates<'a> {
    unions: &'a Unions,
    /// Each union predicate's text, by its name ([`predicate`]). A union's entry is
    /// inserted, empty, before its body is built, so a recursive union meets its own
    /// name here and calls it rather than building it again.
    functions: BTreeMap<String, String>,
    /// The runtime helpers the predicates call.
    runtime: BTreeSet<&'static str>,
}

impl Predicates<'_> {
    /// A JavaScript expression that is `true` exactly when `value` — an expression
    /// without side effects, evaluated as often as the test needs it — belongs to
    /// `tpe`. A conjunction of `===` tests and calls, so it needs no parentheses beside
    /// another `&&` or ahead of a `?`.
    ///
    /// `parameters` binds each type variable in scope — inside a union predicate, the
    /// union's own — to the name of the predicate its argument was given as. `depth`
    /// is how many parameters of nested arrow functions are already in scope, so each
    /// one gets its own name.
    fn test(
        &mut self,
        tpe: &canonical::Type,
        value: &str,
        depth: usize,
        parameters: &HashMap<&Name, String>,
    ) -> Result<String, NoPredicate> {
        match tpe {
            canonical::Type::Unit => Ok(format!("{} === undefined", value)),
            canonical::Type::Tuple(tuple) => {
                let mut tests = vec![
                    format!("Array.isArray({})", value),
                    format!("{}.length === {}", value, tuple.iter().count()),
                ];
                for (index, element) in tuple.iter().enumerate() {
                    tests.push(self.test(
                        element,
                        &format!("{}[{}]", value, index),
                        depth,
                        parameters,
                    )?);
                }
                Ok(tests.join(" && "))
            }
            canonical::Type::Variable(name) => match parameters.get(name) {
                Some(predicate) => Ok(format!("{}({})", predicate, value)),
                None => Err(Box::new((Unpredicated::Variable(name.clone()), None))),
            },
            canonical::Type::Arrow(..) => Err(Box::new((Unpredicated::Function, None))),
            canonical::Type::Record(fields) => {
                // `Reflect.ownKeys` counts every own key — symbols and non-enumerable
                // properties as well as the enumerable strings `Object.keys` lists — and
                // `Object.hasOwn` finds a label only among the value's own, so a name every
                // object inherits, `toString`, is not mistaken for a field. With the count
                // equal to the number of labels and each label found, the own keys are the
                // labels and no others. `Object.keys` counting the same number then makes
                // every one of them enumerable, which the update's spread relies on: a
                // label that is a non-enumerable own property would be found by `hasOwn`,
                // read by an access, and lost by the next update. A field of type `()` is told from a missing one by `hasOwn`,
                // which `=== undefined` could not do.
                let mut tests = vec![
                    format!("typeof {} === \"object\"", value),
                    format!("{} !== null", value),
                    format!("!Array.isArray({})", value),
                    format!("Reflect.ownKeys({}).length === {}", value, fields.len()),
                    format!("Object.keys({}).length === {}", value, fields.len()),
                ];
                for (label, tpe) in fields {
                    tests.push(format!(
                        "Object.hasOwn({}, {})",
                        value,
                        string_literal(label.as_str())
                    ));
                    tests.push(self.test(
                        tpe,
                        &format!("{}{}", value, property(label.as_str())),
                        depth,
                        parameters,
                    )?);
                }
                Ok(tests.join(" && "))
            }
            canonical::Type::Type(name, arguments) => match scalars::scalar_of(name) {
                Some(scalars::INT) => Ok(format!(
                    "typeof {v} === \"bigint\" && BigInt.asIntN(64, {v}) === {v}",
                    v = value
                )),
                Some(scalars::FLOAT) => Ok(format!("typeof {} === \"number\"", value)),
                Some(scalars::BOOL) => Ok(format!("typeof {} === \"boolean\"", value)),
                // One code point: a string of one UTF-16 unit, or of the two a code
                // point past `0xFFFF` takes. An empty string's `codePointAt(0)` is
                // `undefined`, which asks for a length of one and fails it. A lone
                // surrogate is one unit and passes that length, so `isWellFormed`
                // refuses it: a `Char` is a scalar value, and a surrogate is none.
                // `isWellFormed` needs Node 20 or a browser as new as Safari 16.4; the
                // emitted predicate has no fallback, so an older runtime throws a
                // `TypeError` on every `String` and `Char` crossing. That floor was
                // chosen by this spelling, not by the language's owner.
                Some(scalars::CHAR) => Ok(format!(
                    "typeof {v} === \"string\" && {v}.length === ({v}.codePointAt(0) > 0xFFFF ? 2 : 1) && {v}.isWellFormed()",
                    v = value
                )),
                // A string with no surrogate outside a pair, which is what
                // `isWellFormed` asks.
                Some(scalars::STRING) => Ok(format!(
                    "typeof {v} === \"string\" && {v}.isWellFormed()",
                    v = value
                )),
                _ if self.unions.is_list(name) => {
                    self.runtime.insert("$isArrayOf");
                    let mut call = vec![value.to_string()];
                    for argument in arguments {
                        let parameter = format!("$v{}", depth);
                        let test = self.test(argument, &parameter, depth + 1, parameters)?;
                        call.push(format!("({}) => {}", parameter, test));
                    }
                    Ok(format!("$isArrayOf({})", call.join(", ")))
                }
                _ => {
                    let function = self.union(name)?;
                    let mut call = vec![value.to_string()];
                    for argument in arguments {
                        let parameter = format!("$v{}", depth);
                        let test = self.test(argument, &parameter, depth + 1, parameters)?;
                        call.push(format!("({}) => {}", parameter, test));
                    }
                    Ok(format!("{}({})", function, call.join(", ")))
                }
            },
        }
    }

    /// The name of the predicate deciding `union`, building its function first when
    /// this facade has not needed it yet.
    ///
    /// The function takes the value as `$v0` and one predicate per type variable of the
    /// union, `$p0`, `$p1`, … in declaration order. It answers `false` for anything but
    /// a non-null object, and otherwise switches on `$`: each constructor tests its
    /// arguments, read off the fields [`field`] names, against the types it declares
    /// for them, and a `$` naming no constructor of the declaration is `false`. Where a
    /// constructor [`ends_in_itself`], the body is a loop, and that constructor reassigns
    /// `$v0` to its last argument instead of calling the function on it.
    ///
    /// The loop also answers `false` when the links it goes round come back to one of
    /// themselves, which is Brent's cycle check: `$saved` holds one link it has passed,
    /// compared by identity with each later one, and is moved up to the current link after
    /// twice as many steps as the time before.
    fn union(&mut self, union: &QualName) -> Result<String, NoPredicate> {
        let name = predicate(union);
        if self.functions.contains_key(&name) {
            return Ok(name);
        }

        let unions = self.unions;
        let Some(declaration) = unions.0.get(union) else {
            return Err(Box::new((Unpredicated::Undeclared(union.clone()), None)));
        };
        self.functions.insert(name.clone(), String::new());

        // A union no predicate can be built for leaves no entry behind, so another facade
        // declaration naming *that* union meets the same error rather than a call to a
        // function that was never finished. That covers this union only: a mutually
        // recursive union built successfully while this one was still in progress (it
        // found this union's placeholder and used it) keeps its own `functions` entry,
        // even though the removal below just deleted the predicate that entry calls — a
        // facade naming only the other union gets no diagnostic for that.
        match self.union_function(union, &name, declaration) {
            Ok(function) => {
                self.functions.insert(name.clone(), function);
                Ok(name)
            }
            Err(error) => {
                self.functions.remove(&name);
                Err(error)
            }
        }
    }

    /// The text of the function [`Predicates::union`] names `name`, deciding `union`
    /// against `declaration`.
    fn union_function(
        &mut self,
        union: &QualName,
        name: &str,
        declaration: &canonical::UnionType,
    ) -> Result<String, NoPredicate> {
        let predicates: Vec<String> = (0..declaration.variables.len())
            .map(|index| format!("$p{}", index))
            .collect();
        let parameters: HashMap<&Name, String> = declaration
            .variables
            .iter()
            .zip(predicates.iter().cloned())
            .collect();

        let mut cases = Vec::new();
        let mut loops = false;
        for constructor in &declaration.variants {
            // The last argument of a constructor that ends in the union is what the loop
            // goes round on, so it is not among the tests.
            let tail = ends_in_itself(union, declaration, constructor);
            let tested = constructor.type_parameters.len() - usize::from(tail);
            let mut tests = Vec::new();
            for (index, argument) in constructor.type_parameters[..tested].iter().enumerate() {
                let value = format!("$v0.{}", field(index));
                let test =
                    self.test(argument, &value, 1, &parameters)
                        .map_err(|mut no_predicate| {
                            if no_predicate.1.is_none() {
                                no_predicate.1 = Some(union.sibling(&constructor.name));
                            }
                            no_predicate
                        })?;
                tests.push(test);
            }
            if tail {
                loops = true;
                let guard = if tests.is_empty() {
                    String::new()
                } else {
                    format!(
                        "      if (!({})) {{\n        return false;\n      }}\n",
                        tests.join(" && ")
                    )
                };
                cases.push(format!(
                    "    case {}:\n{}      $v0 = $v0.{};\n      continue;",
                    string_literal(constructor.name.as_str()),
                    guard,
                    field(tested)
                ));
                continue;
            }
            let test = if tests.is_empty() {
                "true".to_string()
            } else {
                tests.join(" && ")
            };
            cases.push(format!(
                "    case {}:\n      return {};",
                string_literal(constructor.name.as_str()),
                test
            ));
        }
        cases.push("    default:\n      return false;".to_string());

        let signature: Vec<&str> = std::iter::once("$v0")
            .chain(predicates.iter().map(String::as_str))
            .collect();
        let mut refused = "typeof $v0 !== \"object\" || $v0 === null".to_string();
        let mut advance = "";
        if loops {
            refused.push_str(" || $v0 === $saved");
            advance = "  if (++$steps === $period) {\n    $saved = $v0;\n    $period *= 2;\n    $steps = 0;\n  }\n";
        }
        let mut body = format!(
            "  if ({}) {{\n    return false;\n  }}\n{}  switch ($v0.$) {{\n{}\n  }}",
            refused,
            advance,
            cases.join("\n")
        );
        if loops {
            body = format!(
                "  let $saved;\n  let $steps = 0;\n  let $period = 1;\n{}",
                forever(&body)
            );
        }
        Ok(format!(
            "function {}({}) {{\n{}\n}}",
            name,
            signature.join(", "),
            body
        ))
    }
}

/// Which way a value crosses the boundary, which is which way its lists are converted.
#[derive(Debug, Clone, Copy)]
enum Direction {
    /// An argument, handed to the companion: each list becomes an array.
    Send,
    /// A result, handed back by the companion: each array becomes a list.
    Receive,
}

impl Direction {
    /// The runtime helper converting one list, or one array.
    fn helper(self) -> &'static str {
        match self {
            Direction::Send => "$listToArray",
            Direction::Receive => "$arrayToList",
        }
    }

    /// How the name of a union's conversion in this direction begins ([`conversion`]).
    fn prefix(self) -> &'static str {
        match self {
            Direction::Send => "$send$",
            Direction::Receive => "$receive$",
        }
    }
}

/// The conversions of the lists one facade's signatures hold, built as its declarations
/// need them ([*A list*](self#a-list)).
struct Conversions<'a> {
    unions: &'a Unions,
    /// Each union conversion's text, by its name ([`conversion`]). An entry is inserted,
    /// empty, before its body is built, as [`Predicates::functions`]' are.
    functions: BTreeMap<String, String>,
    /// The runtime helpers the conversions call.
    runtime: BTreeSet<&'static str>,
    /// Whether a value of a union, applied to arguments that do or do not hold a list, can
    /// hold a list. Filled by [`Conversions::holds_list`], and right only between its calls.
    known: HashMap<(QualName, Vec<bool>), bool>,
}

impl Conversions<'_> {
    /// Whether a value of `tpe` can hold a list. `holding` says of each type variable in
    /// scope whether the type it stands for can.
    ///
    /// A union is asked through its constructors, and a recursive one asks about itself, so
    /// the answer is a fixed point: every union met is first taken to hold none, and the
    /// declarations are read again until no answer changes. There are finitely many
    /// questions, a union's arguments being told apart only by whether each holds a list.
    fn holds_list(&mut self, tpe: &canonical::Type, holding: &HashMap<&Name, bool>) -> bool {
        let unions = self.unions;
        loop {
            let before = (
                self.known.len(),
                self.known.values().filter(|k| **k).count(),
            );
            let answer = self.known_to_hold(tpe, holding);

            let open: Vec<(QualName, Vec<bool>)> = self
                .known
                .iter()
                .filter(|(_, holds)| !**holds)
                .map(|(question, _)| question.clone())
                .collect();
            for question in open {
                let Some(declaration) = unions.0.get(&question.0) else {
                    continue;
                };
                let holding: HashMap<&Name, bool> = declaration
                    .variables
                    .iter()
                    .zip(question.1.iter().copied())
                    .collect();
                let holds = declaration
                    .variants
                    .iter()
                    .flat_map(|constructor| &constructor.type_parameters)
                    .any(|argument| self.known_to_hold(argument, &holding));
                if holds {
                    self.known.insert(question, true);
                }
            }

            if before
                == (
                    self.known.len(),
                    self.known.values().filter(|k| **k).count(),
                )
            {
                return answer;
            }
        }
    }

    /// One step of [`Conversions::holds_list`]: the answer `known` gives today, adding each
    /// union it does not list yet as holding none.
    fn known_to_hold(&mut self, tpe: &canonical::Type, holding: &HashMap<&Name, bool>) -> bool {
        match tpe {
            canonical::Type::Unit | canonical::Type::Arrow(..) => false,
            canonical::Type::Variable(name) => holding.get(name).copied().unwrap_or(false),
            canonical::Type::Tuple(tuple) => tuple
                .iter()
                .any(|element| self.known_to_hold(element, holding)),
            canonical::Type::Record(fields) => fields
                .iter()
                .any(|(_, field)| self.known_to_hold(field, holding)),
            canonical::Type::Type(name, _) if self.unions.is_list(name) => true,
            canonical::Type::Type(name, arguments) => {
                let arguments = arguments
                    .iter()
                    .map(|argument| self.known_to_hold(argument, holding))
                    .collect();
                *self.known.entry((name.clone(), arguments)).or_insert(false)
            }
        }
    }

    /// A JavaScript expression that is `value`, a value of `tpe`, with each list in it
    /// converted, or `None` when no value of `tpe` can hold a list and `value` crosses as
    /// it is. `value` is an expression without side effects, evaluated as often as the
    /// conversion needs it.
    ///
    /// `parameters` binds each type variable in scope that stands for a type holding a list
    /// to the name of the conversion its argument was given as; `depth` is
    /// [`Predicates::test`]'s.
    fn convert(
        &mut self,
        direction: Direction,
        tpe: &canonical::Type,
        value: &str,
        depth: usize,
        parameters: &HashMap<&Name, String>,
    ) -> Option<String> {
        let holding = parameters.keys().map(|name| (*name, true)).collect();
        if !self.holds_list(tpe, &holding) {
            return None;
        }

        // A part no list is in is the value's own, and not copied.
        let mut part = |tpe: &canonical::Type, value: String| {
            self.convert(direction, tpe, &value, depth, parameters)
                .unwrap_or(value)
        };

        match tpe {
            canonical::Type::Unit | canonical::Type::Arrow(..) => None,
            canonical::Type::Variable(name) => parameters
                .get(name)
                .map(|conversion| format!("{}({})", conversion, value)),
            canonical::Type::Tuple(tuple) => {
                let elements: Vec<String> = tuple
                    .iter()
                    .enumerate()
                    .map(|(index, element)| part(element, format!("{}[{}]", value, index)))
                    .collect();
                Some(format!("[{}]", elements.join(", ")))
            }
            canonical::Type::Record(fields) => {
                let fields: Vec<String> = fields
                    .iter()
                    .map(|(label, tpe)| {
                        let label = label.as_str();
                        let field = part(tpe, format!("{}{}", value, property(label)));
                        format!("{}: {}", key(label), field)
                    })
                    .collect();
                Some(format!("{{{}}}", fields.join(", ")))
            }
            canonical::Type::Type(name, arguments) => {
                let parameter = format!("$v{}", depth);
                let arguments: Vec<Option<String>> = arguments
                    .iter()
                    .map(|argument| {
                        self.convert(direction, argument, &parameter, depth + 1, parameters)
                            .map(|body| arrow(&parameter, &body))
                    })
                    .collect();
                let function = if self.unions.is_list(name) {
                    self.runtime.insert(direction.helper());
                    direction.helper().to_string()
                } else {
                    let holding: Vec<bool> = arguments.iter().map(Option::is_some).collect();
                    self.union(direction, name, &holding)?
                };
                let call: Vec<String> = std::iter::once(value.to_string())
                    .chain(arguments.into_iter().flatten())
                    .collect();
                Some(format!("{}({})", function, call.join(", ")))
            }
        }
    }

    /// The name of the function converting the lists in a value of `union` applied to
    /// arguments of which `holding` says whether each holds a list, building the function
    /// first when this facade has not needed it yet. `None` for a union the build does not
    /// declare.
    ///
    /// The function takes the value as `$v0` and, for each argument that holds a list, the
    /// conversion of that argument's type, `$p0`, `$p1`, … by the argument's place. A
    /// constructor holding a list is built again around the converted one; a value of any
    /// other constructor is returned as it is.
    ///
    /// Where a constructor [`ends_in_itself`], the body is a loop over `$v0`. Each turn
    /// stores what it has built at `$into[$field]`, which starts as `$root.a`: that
    /// constructor's value holds `undefined` as its last field until the next turn stores
    /// the conversion of the last argument there, and any other value ends the loop, the
    /// function answering `$root.a`.
    fn union(
        &mut self,
        direction: Direction,
        union: &QualName,
        holding: &[bool],
    ) -> Option<String> {
        let unions = self.unions;
        let declaration = unions.0.get(union)?;
        let name = conversion(direction, union, holding);
        if self.functions.contains_key(&name) {
            return Some(name);
        }
        self.functions.insert(name.clone(), String::new());

        let conversions: Vec<(&Name, String)> = declaration
            .variables
            .iter()
            .zip(holding)
            .enumerate()
            .filter(|(_, (_, holds))| **holds)
            .map(|(index, (variable, _))| (variable, format!("$p{}", index)))
            .collect();
        let signature: Vec<&str> = std::iter::once("$v0")
            .chain(
                conversions
                    .iter()
                    .map(|(_, conversion)| conversion.as_str()),
            )
            .collect();
        let signature = signature.join(", ");
        let parameters: HashMap<&Name, String> = conversions.iter().cloned().collect();

        let loops = declaration
            .variants
            .iter()
            .any(|constructor| ends_in_itself(union, declaration, constructor));
        // What a case does with the value it has finished.
        let answer = |value: &str| {
            if loops {
                format!("      $into[$field] = {};\n      return $root.a;", value)
            } else {
                format!("      return {};", value)
            }
        };

        let mut cases = Vec::new();
        for constructor in &declaration.variants {
            let tail = ends_in_itself(union, declaration, constructor);
            let walked = constructor.type_parameters.len() - usize::from(tail);
            let mut converted = false;
            let mut fields = vec![format!("$: {}", string_literal(constructor.name.as_str()))];
            for (index, argument) in constructor.type_parameters[..walked].iter().enumerate() {
                let value = format!("$v0.{}", field(index));
                let argument = self.convert(direction, argument, &value, 1, &parameters);
                converted |= argument.is_some();
                fields.push(format!("{}: {}", field(index), argument.unwrap_or(value)));
            }
            // The last argument of a constructor that ends in the union is a value of the
            // union this function converts, so it holds a list and the value is built
            // again whatever its other arguments hold.
            if tail {
                let last = field(walked);
                fields.push(format!("{}: undefined", last));
                cases.push(format!(
                    "    case {}: {{\n      const $built = {{{}}};\n      $into[$field] = $built;\n      $into = $built;\n      $field = {};\n      $v0 = $v0.{};\n      continue;\n    }}",
                    string_literal(constructor.name.as_str()),
                    fields.join(", "),
                    string_literal(&last),
                    last
                ));
            } else if converted {
                cases.push(format!(
                    "    case {}:\n{}",
                    string_literal(constructor.name.as_str()),
                    answer(&format!("{{{}}}", fields.join(", ")))
                ));
            }
        }
        cases.push(format!("    default:\n{}", answer("$v0")));

        let mut body = format!("  switch ($v0.$) {{\n{}\n  }}", cases.join("\n"));
        if loops {
            body = format!(
                "  const $root = {{a: undefined}};\n  let $into = $root;\n  let $field = \"a\";\n{}",
                forever(&body)
            );
        }
        let function = format!("function {}({}) {{\n{}\n}}", name, signature, body);
        self.functions.insert(name.clone(), function);
        Some(name)
    }
}

/// Whether the last argument of `constructor`, one of `declaration`'s, is `union` itself,
/// applied to `declaration`'s variables in their order: a value of the same type as the one
/// being walked, which the predicate and the conversions of `union` go on to in a loop.
fn ends_in_itself(
    union: &QualName,
    declaration: &canonical::UnionType,
    constructor: &canonical::TypeConstructor,
) -> bool {
    match constructor.type_parameters.last() {
        Some(canonical::Type::Type(name, arguments)) => {
            name == union
                && arguments.len() == declaration.variables.len()
                && arguments
                    .iter()
                    .zip(&declaration.variables)
                    .all(|(argument, variable)| {
                        matches!(argument, canonical::Type::Variable(v) if v == variable)
                    })
        }
        _ => false,
    }
}

/// The statements `body`, indented as a function's body, run again each time they `continue`.
fn forever(body: &str) -> String {
    let body: Vec<String> = body.lines().map(|line| format!("  {}", line)).collect();
    format!("  for (;;) {{\n{}\n  }}", body.join("\n"))
}

/// An arrow function of one parameter answering `body`, which is parenthesised where its
/// `{` would be read as a block. Read off the text: a field access of a record literal
/// begins with the literal's `{` too.
fn arrow(parameter: &str, body: &str) -> String {
    if body.starts_with('{') {
        format!("({}) => ({})", parameter, body)
    } else {
        format!("({}) => {}", parameter, body)
    }
}

/// The types of the first `arity` parameters of the facade signature `tpe`, in order.
fn canonical_parameters(tpe: &canonical::Type, arity: usize) -> Vec<&canonical::Type> {
    let mut parameters = Vec::new();
    let mut rest = tpe;
    while let canonical::Type::Arrow(parameter, result) = rest
        && parameters.len() < arity
    {
        parameters.push(parameter.as_ref());
        rest = result;
    }
    parameters
}

/// The canonical type left once `arity` arrows are taken off the front of `tpe` — a
/// facade signature's result, `tpe` itself for a facade constant.
fn canonical_result(tpe: &canonical::Type, arity: usize) -> &canonical::Type {
    let mut result = tpe;
    for _ in 0..arity {
        match result {
            canonical::Type::Arrow(_, rest) => result = rest,
            _ => break,
        }
    }
    result
}

/// [`canonical_result`] over the typer's type of the same signature, which is the one
/// that can be written out the way the source spells it.
fn typer_result(tpe: &Type, arity: usize) -> &Type {
    let mut result = tpe;
    for _ in 0..arity {
        match result {
            Type::Fun { return_tpe, .. } => result = return_tpe,
            _ => break,
        }
    }
    result
}

// ── Emitting an expression ────────────────────────────────────────────────────

struct Emitter {
    /// How many parameters each of this module's declarations takes.
    arities: HashMap<Name, usize>,
    /// The name each of this module's specialisations is emitted under, with how many
    /// parameters it takes, by its place in [`ir::Module::specialisations`].
    specialisations: Vec<(String, usize)>,
    /// The runtime helpers the emitted text calls.
    runtime: BTreeSet<&'static str>,
    /// The values of other modules the emitted text mentions, by the package and the
    /// module declaring each.
    imports: BTreeMap<(String, String), BTreeSet<String>>,
    /// The module being emitted, package included, which tells a constructor it declares
    /// from one another module does — of this package or of another.
    module: ModuleName,
    /// The constructors of no arguments another module declares that the emitted text
    /// mentions, by the name each is hoisted to. This module hoists its own constant for
    /// each, since the declaring module exports none.
    imported_constructors: BTreeMap<String, Name>,
    errors: Vec<Error>,
    /// The declaration being emitted, which an [`Error::Unsupported`] names.
    declaration: Option<Name>,
    /// How many parameters the loop of the function being emitted reassigns, which is how
    /// many arguments a marked call has to supply to be a `continue` (see
    /// [`Emitter::function`]). Nought outside a function that loops.
    loop_parameters: usize,
    /// The `let`-bound function the loop being written is of, or `None` where it is a
    /// declaration's or there is no loop.
    loop_function: Option<String>,
    /// The labelled blocks being written in the function being emitted, outermost first
    /// ([`Emitter::jumping_let`]).
    labels: Vec<Label>,
    /// The names of the locals the emitted text has read or called.
    read: BTreeSet<String>,
    /// The locals in scope, by the name the IR gives each: a parameter, a pattern's variable
    /// or a name a `let` binds, put here by [`Emitter::scoped`]. A `let`-bound function is here
    /// with how many parameters it is emitted with, and any other local with `None`, since it
    /// is a value called one argument at a time.
    locals: HashMap<String, Option<usize>>,
    /// The declarations of this module that the emitted text reads by their second name
    /// ([`Emitter::top_level`]).
    hidden: BTreeSet<Name>,
}

/// The function a loop is written for.
#[derive(Clone)]
enum Looping {
    Declaration,
    /// The function a `let` binds to this name.
    Local(String),
}

/// A labelled block being written, which a marked call of `function` breaks out of.
struct Label {
    name: String,
    /// The `let`-bound function whose body stands right after the block.
    function: String,
    /// Whether a call has broken out of it.
    reached: bool,
}

impl Emitter {
    fn unsupported(&mut self, construct: Construct, span: NodeSpan) -> String {
        self.errors.push(Error::Unsupported {
            construct,
            declaration: self.declaration.clone().unwrap_or_else(|| Name::new("")),
            span,
        });
        // Never part of an emitted module: an error means `emit` answers `Err`.
        String::new()
    }

    /// Refuse a reference that still carries obligations: the pass that resolves them did
    /// not reach it, and nothing here says which function answers.
    fn refuse_obligations(
        &mut self,
        reference: &ir::Reference,
        context: &[ir::Predicate],
        span: NodeSpan,
    ) {
        if context.is_empty() {
            return;
        }
        self.errors.push(Error::Unspecialised {
            declaration: self.declaration.clone().unwrap_or_else(|| Name::new("")),
            name: Name::new(reference.name.clone()),
            span,
        });
    }

    /// One declaration of this module — an ordinary one, an instance's member or a
    /// specialisation — as the function or the constant it emits as, appended to `functions`
    /// or to `constants` under `item`. `name` is what it is emitted under.
    ///
    /// # A declaration that calls itself in tail position
    ///
    /// A declaration with at least one self tail call — an [`ir::TypedTermKind::Apply`] the IR
    /// marks `self_tail_call` — is emitted as a loop, so that the call is a jump and not a
    /// frame ([*Recursion and tail
    /// calls*](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#recursion-and-tail-calls)):
    ///
    /// ```text
    /// function count(acc, n) {
    ///   let $next0, $next1;
    ///   for (;; acc = $next0, n = $next1) {
    ///     <the body as statements, each path ending in `return` or in a marked call>
    ///   }
    /// }
    /// ```
    ///
    /// A marked call is `$next0 = <first argument>; $next1 = <second argument>; continue;`:
    /// every new argument is evaluated, left to right, into its own temporary before any
    /// parameter changes, so one computed from the old value of another reads that old value
    /// (the arguments of `swap b a` cross over); and only then does the `for`'s update clause
    /// assign them all, which `continue` runs. Every other path out of the body `return`s, so
    /// the update clause is reached by a marked call and by nothing else. A declaration with no
    /// marked call has no loop and no temporaries: it is `return <body>;` as it always was.
    ///
    /// **Why the update clause, and not an assignment at the call.** A marked call is
    /// written inside a `case` branch whose pattern may bind a name a parameter already has —
    /// `count acc n = case n of … Succ n -> count (Succ acc) n`, which [Variable
    /// patterns](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#variable-patterns) allows — and a leaf declares
    /// its bindings as `const`s, so a plain `n = $next1` inside that leaf would assign the
    /// binding, not the parameter, and throw. The update clause is outside every block the
    /// body opens, so it names the parameter. The temporaries are `$next0`, `$next1`, … for
    /// the same reason: `$` and a word that is not in [`RESERVED`], so no Zelkova name is one
    /// (see [`mangle`]). They are declared once, ahead of the loop, because the update
    /// clause cannot see the loop body's block; a recursive call that is *not* a tail call
    /// is a call of the function and has temporaries of its own.
    ///
    /// **Where the loop is, relative to a `case`.** [`Emitter::case_expression`] emits a
    /// `case` as an immediately invoked arrow function, and `continue` does not cross a
    /// function boundary, so a `case` holding a marked call is not emitted that way: the
    /// loop is the outermost thing in the function and [`Emitter::tail`] emits the `if`s,
    /// `case`s and `let`s on the path to a marked call as *statements*, down to the call, in the
    /// positions the chapter calls tail position and no others. Everything off that
    /// path — an argument, a scrutinee, a condition, an arm holding no marked call — is
    /// emitted exactly as it is in a declaration with no loop, a `case` among them, and
    /// no marked call is ever inside an arrow function. The alternative passed over was to
    /// keep the immediately invoked function and have it answer a value that says "call
    /// again", which allocates on every iteration and has to be told apart from a result.
    ///
    /// What a loop does not do: mutual tail recursion is not rewritten, because the mark is
    /// only ever set on a call to the function it is written in
    /// ([`ir::tail`'s account](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#recursion-and-tail-calls)
    /// carries no guarantee for it), and a call it does not mark stays a call, however it is
    /// written. An instance's member and a specialisation are looped on their own marks, which
    /// name that binding or that copy.
    ///
    /// **A lambda in a loop.** A lambda may outlive the iteration that made it — it is returned,
    /// or is an argument of the next call — and a parameter it named would by then have been
    /// reassigned under it. So where the body holds a lambda ([`holds_lambda`]), the loop
    /// reassigns parameters of its own, and each iteration declares the source's names afresh:
    ///
    /// ```text
    /// function count($loop0, $loop1) {
    ///   let $next0, $next1;
    ///   for (;; $loop0 = $next0, $loop1 = $next1) {
    ///     const acc = $loop0, n = $loop1;
    ///     <the body as above>
    ///   }
    /// }
    /// ```
    ///
    /// A `const` in a loop's block is a new binding on each pass, so a lambda keeps the values
    /// of its iteration. A name a pattern binds is a `const` of a block already, and needs
    /// nothing. The other functions the emitter writes into a body capture no parameter past
    /// the iteration: the immediately invoked one of a `case` runs before it ends, an
    /// accessor captures nothing, and a constructor used as a value takes arguments of its
    /// own. A function a `let` binds is counted with the lambdas, since the IR holds it as
    /// one, and the immediately invoked function of a `let` runs before the iteration ends.
    ///
    /// # A function a `let` binds
    ///
    /// A `let`-bound function whose body holds a marked call of itself is emitted as the same
    /// loop, by [`Emitter::function`], inside the block of its `let`. It is a JavaScript
    /// function of its own, so its temporaries and its `$loop0`, `$loop1`, … may repeat the
    /// names of a loop around it, and a `continue` in it is for its own loop.
    fn binding(
        &mut self,
        item: Item,
        name: &str,
        body: &ir::Body,
        functions: &mut Vec<String>,
        constants: &mut HashMap<Item, String>,
    ) {
        if body.parameters.is_empty() {
            let expression = self.expression(&body.expression);
            constants.insert(item, format!("const {} = {};", name, expression));
            return;
        }

        let parameters: Vec<&str> = body
            .parameters
            .iter()
            .map(|parameter| parameter.name.as_str())
            .collect();
        let locals = body
            .parameters
            .iter()
            .map(|parameter| (parameter.name.clone(), None))
            .collect();
        let looping = has_tail_call(&body.expression).then_some(Looping::Declaration);

        functions.push(self.scoped(locals, |emitter| {
            emitter.function(name, &parameters, &body.expression, looping, 0)
        }));
    }

    /// The text of the JavaScript function `name` at `depth` levels of two spaces, of the
    /// parameters the source names and the body `body`: a declaration's, or a `let`-bound
    /// function's. The caller puts the parameters in scope. `looping` says that the body
    /// holds a marked call of this function, and which kind of function it is; the loop is
    /// the one [`Emitter::binding`] describes.
    fn function(
        &mut self,
        name: &str,
        source: &[&str],
        body: &TypedTerm,
        looping: Option<Looping>,
        depth: usize,
    ) -> String {
        let pad = "  ".repeat(depth);
        let parameters: Vec<String> = source
            .iter()
            .enumerate()
            .map(|(position, parameter)| parameter_name(position, parameter))
            .collect();

        // A JavaScript function of its own: no `continue` and no `break` crosses into it.
        let (loop_parameters, loop_function) = match &looping {
            None => (0, None),
            Some(Looping::Declaration) => (parameters.len(), None),
            Some(Looping::Local(function)) => (parameters.len(), Some(function.clone())),
        };
        let outer_parameters = std::mem::replace(&mut self.loop_parameters, loop_parameters);
        let outer_function = std::mem::replace(&mut self.loop_function, loop_function);
        let outer_labels = std::mem::take(&mut self.labels);
        let statements = match looping {
            None => self.returned(body, depth + 1),
            Some(_) => self.tail(body, depth + 2),
        };
        self.loop_parameters = outer_parameters;
        self.loop_function = outer_function;
        self.labels = outer_labels;

        if looping.is_none() {
            return format!(
                "{pad}function {}({}) {{\n{}\n{pad}}}",
                name,
                parameters.join(", "),
                statements
            );
        }

        let temporaries: Vec<String> = (0..parameters.len()).map(next_argument).collect();
        let assign = |to: &[String], from: &[String]| {
            let assignments: Vec<String> = to
                .iter()
                .zip(from)
                .map(|(to, from)| format!("{} = {}", to, from))
                .collect();
            assignments.join(", ")
        };
        // What the function takes and the loop reassigns, and what opens each iteration.
        let (reassigned, opening) = if holds_lambda(body) {
            let reassigned: Vec<String> = (0..parameters.len()).map(loop_parameter).collect();
            let opening = format!("{pad}    const {};\n", assign(&parameters, &reassigned));
            (reassigned, opening)
        } else {
            (parameters, String::new())
        };
        format!(
            "{pad}function {}({}) {{\n{pad}  let {};\n{pad}  for (;; {}) {{\n{}{}\n{pad}  }}\n{pad}}}",
            name,
            reassigned.join(", "),
            temporaries.join(", "),
            assign(&reassigned, &temporaries),
            opening,
            statements
        )
    }

    /// `term`, which is in tail position of a function that loops, as the statements of
    /// the loop body at `depth` levels of two spaces: each path through them ends in a
    /// `return` of the function's value or in a marked call's `continue`.
    ///
    /// A term with no marked call in it is what [`Emitter::returned`] makes of it, however it
    /// is built, so an arm that never calls the declaration is emitted as it would be with no
    /// loop at all.
    /// One with a marked call is taken apart along the positions the mark passes through:
    /// an `if` becomes an `if` statement, a `case` becomes the statements of its decision
    /// tree ([`Emitter::case_statements`]), a `let` becomes a block whose last statements are
    /// those of the expression after `in`, and a marked call becomes [`Emitter::tail_call`]. Where
    /// a marked call is of the function the `let` binds, that function's body is on the path too
    /// ([`Emitter::jumping_let`]).
    /// [`has_tail_call`] reads the same four, which is what keeps the two in step.
    fn tail(&mut self, term: &TypedTerm, depth: usize) -> String {
        let pad = "  ".repeat(depth);

        if !has_tail_call(term) {
            return self.returned(term, depth);
        }

        match &term.kind {
            TypedTermKind::Apply { .. } => self.tail_call(term, depth),
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => {
                let cond = self.expression(cond);
                let true_branch = self.tail(true_branch, depth + 1);
                let false_branch = self.tail(false_branch, depth + 1);
                format!(
                    "{pad}if ({cond}) {{\n{true_branch}\n{pad}}} else {{\n{false_branch}\n{pad}}}",
                    pad = pad,
                    cond = cond,
                    true_branch = true_branch,
                    false_branch = false_branch,
                )
            }
            TypedTermKind::Case {
                scrutinee,
                branches,
                form,
            } => self.case_statements(scrutinee, branches, *form, depth),
            TypedTermKind::Let { groups, body } => self.let_block(groups, body, depth, true),
            _ => self.returned(term, depth),
        }
    }

    /// `term` as statements that return its value, at `depth` levels of two spaces: a block
    /// for a `let`, and `return <expression>;` for anything else.
    fn returned(&mut self, term: &TypedTerm, depth: usize) -> String {
        match &term.kind {
            TypedTermKind::Let { groups, body } => self.let_block(groups, body, depth, false),
            _ => format!("{}return {};", "  ".repeat(depth), self.expression(term)),
        }
    }

    /// A `let` as a block standing among statements at `depth` levels of two spaces. The
    /// block is its scope: the names it binds may be ones the statements around it bind or
    /// read, a parameter of the function included.
    fn let_block(
        &mut self,
        groups: &[Vec<TypedLetTerm>],
        body: &TypedTerm,
        depth: usize,
        tail: bool,
    ) -> String {
        let pad = "  ".repeat(depth);
        let statements = self.let_statements(groups, body, depth + 1, tail);
        format!("{pad}{{\n{statements}\n{pad}}}")
    }

    /// The statements of a `let`: its functions, then its other bindings in the order of
    /// `groups`, then the expression after `in`, returned — or, where `tail` says that it is
    /// on the path to a marked call, the statements [`Emitter::tail`] makes of it. The caller
    /// gives them a scope. This module's *A `let`* section is the account.
    fn let_statements(
        &mut self,
        groups: &[Vec<TypedLetTerm>],
        body: &TypedTerm,
        depth: usize,
        tail: bool,
    ) -> String {
        let bindings: Vec<&TypedLetTerm> = groups.iter().flatten().collect();
        if tail
            && let [binding] = bindings.as_slice()
            && let (parameters, value) = local_function(&binding.value)
            && parameters == ["_"]
            && has_tail_call(value)
            && !calls_itself(value, &binding.binder.name)
        {
            return self.jumping_let(&binding.binder.name, value, body, depth);
        }

        let names = bindings
            .iter()
            .map(|binding| {
                let (parameters, _) = local_function(&binding.value);
                let arity = (!parameters.is_empty()).then_some(parameters.len());
                (binding.binder.name.clone(), arity)
            })
            .collect();

        self.scoped(names, |emitter| {
            let pad = "  ".repeat(depth);
            let mut functions = Vec::new();
            let mut values = Vec::new();

            for binding in bindings {
                let name = mangle(&binding.binder.name);
                let (parameters, value) = local_function(&binding.value);
                if parameters.is_empty() {
                    let value = emitter
                        .destructured(value)
                        .unwrap_or_else(|| emitter.expression(value));
                    values.push(format!("{pad}const {name} = {value};"));
                    continue;
                }

                let shadowed = parameters
                    .iter()
                    .map(|parameter| (parameter.to_string(), None))
                    .collect();
                let looping = calls_itself(value, &binding.binder.name)
                    .then(|| Looping::Local(binding.binder.name.clone()));
                functions.push(emitter.scoped(shadowed, |emitter| {
                    emitter.function(&name, &parameters, value, looping, depth)
                }));
            }

            let mut statements = functions;
            statements.extend(values);
            statements.push(if tail {
                emitter.tail(body, depth)
            } else {
                emitter.returned(body, depth)
            });
            statements.join("\n")
        })
    }

    /// A `let` on the path to a marked call whose one binding is the function `name` of no
    /// arguments, `value`, that marked calls jump to, as the statements of its block at `depth`:
    ///
    /// ```text
    /// $jump0: {
    ///   <the expression after `in`, a marked call of the function being `break $jump0;`>
    /// }
    /// <the function's body>
    /// ```
    ///
    /// Both are written by [`Emitter::tail`]: every path of the labelled block that does not
    /// `break` out of it `return`s or `continue`s, so the function's body is reached by those
    /// calls alone, and a marked call in it still reaches the loop of the function the `let`
    /// is written in. With no such call there is
    /// neither the label nor that body. Labels nest and a label is not a binding, so the count of
    /// the ones open is enough to name each. A use of the function that is not a jump needs the
    /// function, which is then declared ahead of them, as it is where nothing jumps to it.
    fn jumping_let(
        &mut self,
        name: &str,
        value: &TypedTerm,
        body: &TypedTerm,
        depth: usize,
    ) -> String {
        let pad = "  ".repeat(depth);
        let read_outside = self.read.remove(name);

        self.scoped(vec![(name.to_owned(), Some(1))], |emitter| {
            emitter.labels.push(Label {
                name: format!("$jump{}", emitter.labels.len()),
                function: name.to_owned(),
                reached: false,
            });
            let body = emitter.tail(body, depth + 1);
            let label = emitter.labels.pop().filter(|label| label.reached);
            let jumped_to = label.map(|label| (label.name, emitter.tail(value, depth)));

            let mut statements = Vec::new();
            if emitter.read.contains(name) || jumped_to.is_none() {
                let errors = emitter.errors.len();
                let value = emitter.returned(value, depth + 1);
                if jumped_to.is_some() {
                    // What is refused in `value` was refused as it was written above.
                    emitter.errors.truncate(errors);
                }
                statements.push(format!(
                    "{pad}function {}({}) {{\n{value}\n{pad}}}",
                    mangle(name),
                    wildcard(0)
                ));
            }
            if read_outside {
                emitter.read.insert(name.to_owned());
            }
            match jumped_to {
                Some((label, value)) => {
                    statements.push(format!("{pad}{label}: {{\n{body}\n{pad}}}"));
                    statements.push(value);
                }
                None => statements.push(format!("{pad}{{\n{body}\n{pad}}}")),
            }
            statements.join("\n")
        })
    }

    /// What a [`CaseForm::Destructure`] match `value` is bound to: the read of the variable's
    /// part of the value taken apart, `$let1[0]`, or that value itself, `$let1`, for a pattern
    /// with no variable. `None` for any other `value`, and for a match whose pattern holds
    /// a hole, which emitting it as a `case` refuses.
    ///
    /// The tests of the decision tree are passed over: canonicalization has rejected a
    /// pattern that can fail, so each could only succeed.
    fn destructured(&mut self, value: &TypedTerm) -> Option<String> {
        let TypedTermKind::Case {
            scrutinee,
            branches,
            form: CaseForm::Destructure,
        } = &value.kind
        else {
            return None;
        };
        if branches
            .iter()
            .any(|(pattern, _)| pattern_hole(pattern).is_some())
        {
            return None;
        }

        let declaration = self.declaration.clone().unwrap_or_else(|| Name::new(""));
        let mut tree = &decision_tree(&scrutinee.tpe, branches, &declaration);
        while let Decision::Test { matched: next, .. } | Decision::Shared { branch: next, .. } =
            tree
        {
            tree = next;
        }
        let Decision::Leaf { bindings, body } = tree else {
            return None;
        };
        let TypedTermKind::Identifier { reference, .. } = &body.kind else {
            return None;
        };
        let Some(binding) = bindings
            .iter()
            .find(|binding| binding.name == reference.name)
        else {
            // The pattern binds no variable, and the body is the scrutinee again.
            return Some(self.expression(body));
        };
        let root = self.expression(scrutinee);
        Some(occurrence_expr(&root, &binding.occurrence))
    }

    /// What `emit` answers with `names` in scope: each a name the source binds, with the
    /// arity of the `let`-bound function it is, or `None` for anything else. What each name
    /// was outside is put back afterwards.
    fn scoped<T>(
        &mut self,
        names: Vec<(String, Option<usize>)>,
        emit: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer: Vec<(String, Option<Option<usize>>)> = names
            .into_iter()
            .map(|(name, arity)| {
                let outer = self.locals.insert(name.clone(), arity);
                (name, outer)
            })
            .collect();
        let emitted = emit(self);
        // Backwards, so that a name bound twice ends at what it was before the first.
        for (name, outer) in outer.into_iter().rev() {
            match outer {
                Some(arity) => self.locals.insert(name, arity),
                None => self.locals.remove(&name),
            };
        }
        emitted
    }

    /// The name a reference to the declaration `name` of this module is emitted as: its own,
    /// or its second one ([`unhidden`]) where a local of the same name is in scope and would be
    /// what JavaScript reads. This module's *A declaration a local hides* section is the account.
    fn top_level(&mut self, name: &Name) -> String {
        if !self.locals.contains_key(name.as_str()) {
            return mangle(name.as_str());
        }
        self.hidden.insert(name.clone());
        unhidden(name)
    }

    /// A marked call as the statements that start the next iteration: each argument into
    /// its own `$next` temporary, in the order written, then `continue`. The loop's update
    /// clause assigns the parameters from them ([`Emitter::binding`]).
    ///
    /// A call of a function other than the one the loop is of, or one that supplies a number
    /// of arguments other than the loop's parameters — neither of which the mark allows — is
    /// emitted as the call it is, so that a disagreement between the two passes costs the
    /// stack and not the answer.
    ///
    /// A marked call of a function a `let` binds that is jumped to is a `break` out of the
    /// block that function's body follows ([`Emitter::jumping_let`]).
    fn tail_call(&mut self, term: &TypedTerm, depth: usize) -> String {
        let pad = "  ".repeat(depth);

        let mut arguments = Vec::new();
        let mut head = term;
        while let TypedTermKind::Apply { fun, arg, .. } = &head.kind {
            arguments.push(arg.as_ref());
            head = fun;
        }
        arguments.reverse();

        // The `let`-bound function the call is of, or `None` for a declaration.
        let local = match &head.kind {
            TypedTermKind::Identifier { reference, .. }
                if reference.kind == ReferenceKind::Local =>
            {
                Some(reference.name.as_str())
            }
            _ => None,
        };
        if let Some(name) = local
            && let Some(label) = self.labels.iter_mut().rfind(|label| label.function == name)
        {
            label.reached = true;
            return format!("{}break {};", pad, label.name);
        }
        // A `continue` starts the loop being written again, so the call has to be of the
        // function that loop is of.
        if self.loop_function.as_deref() != local {
            return format!("{}return {};", pad, self.expression(term));
        }

        if arguments.len() != self.loop_parameters {
            return format!("{}return {};", pad, self.expression(term));
        }

        let mut lines: Vec<String> = arguments
            .into_iter()
            .enumerate()
            .map(|(position, argument)| {
                format!(
                    "{}{} = {};",
                    pad,
                    next_argument(position),
                    self.expression(argument)
                )
            })
            .collect();
        lines.push(format!("{}continue;", pad));
        lines.join("\n")
    }

    fn curry(&mut self, function: &str, arity: usize) -> String {
        self.runtime.insert("$curry");
        format!("$curry({}, {})", function, arity)
    }

    /// One `module foreign` facade declaration's forwarding code, appended to
    /// `functions` or `constants` — a plain function at arity one or more, a `const`
    /// at arity zero — plus the companion import it needs, appended to
    /// `companion_imports`, and any union predicate its boundary check calls, added to
    /// `predicates`. See this module's doc comment, "The boundary check", for what the
    /// forwarding code does with the companion's result.
    ///
    /// A signature marked `unsafe` calls the companion directly. One that is not declares
    /// an effect ([An effectful
    /// facade](https://francois.monniot.eu/zelkova-lang/spec/interop.html#an-effectful-facade)), and its forwarding
    /// code is the `Task` this module's *A facade* section describes. A result type no predicate decides
    /// pushes [`Error::NoPredicate`] and appends nothing.
    #[allow(clippy::too_many_arguments)]
    fn facade_declaration(
        &mut self,
        canonical: &canonical::Module,
        index: usize,
        declaration: &ir::Declaration,
        predicates: &mut Predicates,
        conversions: &mut Conversions,
        functions: &mut Vec<String>,
        constants: &mut HashMap<Item, String>,
        companion_imports: &mut Vec<String>,
    ) {
        let item = Item::Declaration(index);
        let (signature, marked_unsafe) = match canonical.values.get(&declaration.name) {
            Some(Value::TypedValue {
                marked_unsafe, tpe, ..
            }) => (tpe, *marked_unsafe),
            _ => {
                self.errors.push(Error::NoSignature {
                    name: declaration.name.clone(),
                    span: declaration.spans.first(),
                });
                return;
            }
        };

        // What the companion hands back: the signature with the arrows of its own
        // parameter list — `arity` of them — taken off the front. For an effect, the
        // payload of the `Task (Result Failure a)` that remains.
        let result = canonical_result(signature, declaration.arity);
        let result = if marked_unsafe {
            result
        } else {
            match canonical::effectful_result_payload(result) {
                Some(payload) => payload,
                None => {
                    self.errors.push(Error::NotAnEffect {
                        name: declaration.name.clone(),
                        span: declaration.spans.first(),
                    });
                    return;
                }
            }
        };

        // The companion's export is imported under an alias — never the plain name,
        // which this method is about to declare a local binding under, and a module
        // cannot import and declare the same name twice.
        let local = mangle(declaration.name.as_str());
        let alias = companion_alias(declaration.name.as_str());
        let parameters: Vec<String> = (0..declaration.arity).map(field).collect();

        // What a parameter holding a list is handed over as: a `const` of its own, outside
        // the `try` around the call, so a failure to convert is not the companion's.
        let mut sent: Vec<String> = Vec::new();
        let mut arguments = parameters.clone();
        for (index, tpe) in canonical_parameters(signature, declaration.arity)
            .into_iter()
            .enumerate()
        {
            let converted =
                conversions.convert(Direction::Send, tpe, &field(index), 0, &HashMap::new());
            if let Some(converted) = converted {
                sent.push(format!("const $argument{} = {};", index, converted));
                arguments[index] = format!("$argument{}", index);
            }
        }
        let call = format!("{}({})", alias, arguments.join(", "));

        // `None` is a `()` result: discarded, so nothing is checked.
        let test = if matches!(result, canonical::Type::Unit) {
            None
        } else {
            match predicates.test(result, "$returned", 0, &HashMap::new()) {
                Ok(test) => Some(test),
                Err(no_predicate) => {
                    let (found, constructor) = *no_predicate;
                    self.errors.push(Error::NoPredicate {
                        name: declaration.name.clone(),
                        span: declaration.spans.first(),
                        found,
                        constructor,
                    });
                    return;
                }
            }
        };

        // The checked result with each array of a list's place made that list.
        let received =
            conversions.convert(Direction::Receive, result, "$returned", 0, &HashMap::new());

        companion_imports.push(format!("{} as {}", declaration.name.as_str(), alias));

        if !marked_unsafe {
            let export = format!(
                "{}.{}",
                self.module.name().as_str(),
                declaration.name.as_str()
            );
            self.runtime.insert("$effect");
            let check = match &test {
                Some(test) => format!("($returned) => {}", test),
                None => "null".to_string(),
            };
            let received = match &received {
                Some(received) => format!(", {}", arrow("$returned", received)),
                None => String::new(),
            };
            let effect = format!(
                "$effect(() => {}, {}, {}, $k{})",
                call,
                check,
                string_literal(&export),
                received
            );
            // The arguments are converted each time the `Task` is run, since a companion
            // may write to the arrays one run handed it.
            let task = if sent.is_empty() {
                format!("{{$: \"Task\", a: ($k) => {}}}", effect)
            } else {
                format!(
                    "{{$: \"Task\", a: ($k) => {{\n    {}\n    return {};\n  }}}}",
                    sent.join("\n    "),
                    effect
                )
            };
            if declaration.arity == 0 {
                constants.insert(item, format!("const {} = {};", local, task));
            } else {
                functions.push(format!(
                    "function {}({}) {{\n  return {};\n}}",
                    local,
                    parameters.join(", "),
                    task
                ));
            }
            return;
        }

        let export = format!(
            "{}.{}",
            self.module.name().as_str(),
            declaration.name.as_str()
        );

        let sent: String = sent
            .iter()
            .map(|statement| format!("  {}\n", statement))
            .collect();

        let Some(test) = test else {
            if declaration.arity == 0 {
                constants.insert(item, format!("const {} = undefined;", local));
            } else {
                self.runtime.insert("$abort");
                functions.push(format!(
                    "function {}({}) {{\n{}{}\n  return undefined;\n}}",
                    local,
                    parameters.join(", "),
                    sent,
                    guarded_call(&call, None, &export)
                ));
            }
            return;
        };

        self.runtime.insert("$abort");
        let description = string_literal(&format!(
            "`{}.{}`'s companion returned a value its declared type, `{}`, does not admit",
            self.module.name().as_str(),
            declaration.name.as_str(),
            typer_result(&declaration.tpe, declaration.arity)
        ));
        let checked = format!(
            "{} ? {} : $abort({})",
            test,
            received.as_deref().unwrap_or("$returned"),
            description
        );

        if declaration.arity == 0 {
            constants.insert(
                item,
                format!("const {} = (($returned) => {})({});", local, checked, alias),
            );
        } else {
            functions.push(format!(
                "function {}({}) {{\n{}{}\n  return {};\n}}",
                local,
                parameters.join(", "),
                sent,
                guarded_call(&call, Some("$returned"), &export),
                checked
            ));
        }
    }

    fn expression(&mut self, term: &TypedTerm) -> String {
        match &term.kind {
            TypedTermKind::Int(i) => format!("{}n", i),
            TypedTermKind::Float(f) => float_literal(*f),
            TypedTermKind::Char(c) => char_literal(*c),
            TypedTermKind::String(s) => string_literal(s),
            TypedTermKind::Identifier { reference, context } => {
                self.refuse_obligations(reference, context, term.span);
                self.value(&reference.name, &reference.kind, term.span)
            }
            TypedTermKind::Apply { .. } => self.application(term),
            TypedTermKind::If {
                cond,
                true_branch,
                false_branch,
            } => {
                let cond = self.operand(cond);
                let true_branch = self.expression(true_branch);
                let false_branch = self.expression(false_branch);
                format!("{} ? {} : {}", cond, true_branch, false_branch)
            }
            TypedTermKind::Tuple(tuple) => {
                let elements: Vec<String> = tuple
                    .iter()
                    .map(|element| self.expression(element))
                    .collect();
                format!("[{}]", elements.join(", "))
            }
            TypedTermKind::Case {
                scrutinee,
                branches,
                form,
            } => self.case_expression(scrutinee, branches, *form),
            TypedTermKind::Unit => "undefined".to_string(),
            TypedTermKind::Let { groups, body } => format!(
                "(() => {{\n{}\n}})()",
                self.let_statements(groups, body, 1, false)
            ),
            TypedTermKind::Fun { param, body } => {
                let parameter = parameter_name(0, &param.name);
                let body = self.scoped(vec![(param.name.clone(), None)], |emitter| {
                    emitter.expression(body)
                });
                arrow(&parameter, &body)
            }
            TypedTermKind::Hole => self.unsupported(Construct::Hole, term.span),
            TypedTermKind::Record(fields) => {
                format!("{{{}}}", self.record_fields(fields).join(", "))
            }
            TypedTermKind::Update { record, fields } => {
                // The record updated is evaluated first, once, by the spread; the fields
                // follow in the order written, and a label the update names replaces the
                // one the spread copied.
                let record = self.expression(record);
                let mut entries = vec![format!("...{}", record)];
                entries.extend(self.record_fields(fields));
                format!("{{{}}}", entries.join(", "))
            }
            TypedTermKind::Access { record, label, .. } => {
                let record = self.operand(record);
                format!("{}{}", record, property(label.as_str()))
            }
            TypedTermKind::Accessor { label, .. } => {
                format!("(r) => r{}", property(label.as_str()))
            }
        }
    }

    /// The `label: value` entries of a record or an update, in the order the source wrote
    /// the fields, each value emitted as it is reached: an object literal evaluates its
    /// entries in the order they stand ([Order of
    /// evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation)).
    fn record_fields(&mut self, fields: &[ir::Field<TypedTerm>]) -> Vec<String> {
        fields
            .iter()
            .map(|field| {
                let value = self.expression(&field.value);
                format!("{}: {}", key(field.label.as_str()), value)
            })
            .collect()
    }

    /// An expression in a position where a conditional or an arrow function has to be
    /// parenthesised: the condition of another conditional, the function of a call, and
    /// the record a field is read off.
    fn operand(&mut self, term: &TypedTerm) -> String {
        let text = self.expression(term);
        match term.kind {
            TypedTermKind::If { .. }
            | TypedTermKind::Accessor { .. }
            | TypedTermKind::Fun { .. } => format!("({})", text),
            _ => text,
        }
    }

    /// A name used as a value rather than called.
    fn value(&mut self, name: &str, kind: &ReferenceKind, span: NodeSpan) -> String {
        match kind {
            ReferenceKind::Local => {
                self.read.insert(name.to_owned());
                match self.locals.get(name).copied().flatten() {
                    Some(arity) if arity >= 2 => self.curry(&mangle(name), arity),
                    _ => mangle(name),
                }
            }
            ReferenceKind::Specialised(index) => match self.specialisation(*index) {
                Some((local, arity)) if arity >= 2 => self.curry(&local, arity),
                Some((local, _)) => local,
                None => self.unspecialised(name, span),
            },
            ReferenceKind::InstanceMember(member) => {
                let local = self.instance_member(member);
                if member.arity >= 2 {
                    self.curry(&local, member.arity)
                } else {
                    local
                }
            }
            ReferenceKind::TopLevel(qname) => {
                let unqualified = qname.unqualified_name();
                let local = self.top_level(&unqualified);
                match self.arities.get(&unqualified).copied() {
                    Some(arity) if arity >= 2 => self.curry(&local, arity),
                    _ => local,
                }
            }
            ReferenceKind::Foreign(qname, package, arity) => {
                let local = self.import(qname, package);
                if *arity >= 2 {
                    self.curry(&local, *arity)
                } else {
                    local
                }
            }
            ReferenceKind::Constructor(ctor) => {
                if scalars::BOOL.declares(&ctor.union) {
                    match ctor.name.as_str() {
                        "True" => return "true".to_string(),
                        "False" => return "false".to_string(),
                        _ => {}
                    }
                }

                match ctor.arity {
                    0 => {
                        let local = hoisted(&ctor.union, &ctor.name);
                        // Compares the full identity field-wise instead of allocating a
                        // throwaway `ModuleName` just to compare it against `self.module`.
                        let declared_here = *ctor.union.package() == *self.module.package()
                            && ctor.union.module_name() == *self.module.name();
                        if !declared_here {
                            self.imported_constructors
                                .insert(local.clone(), ctor.name.clone());
                        }
                        local
                    }
                    arity => {
                        let parameters: Vec<String> = (0..arity).map(field).collect();
                        let function = format!(
                            "({}) => ({})",
                            parameters.join(", "),
                            tagged(&ctor.name, parameters.clone())
                        );
                        if arity >= 2 {
                            self.curry(&function, arity)
                        } else {
                            function
                        }
                    }
                }
            }
        }
    }

    /// The local name the value `qname` of another module is imported under, recording
    /// the import so the module's import section names it.
    fn import(&mut self, qname: &QualName, package: &PackageName) -> String {
        let module = qname.module_name().as_str().to_string();
        let name = qname.unqualified_name().as_str().to_string();
        self.import_export(package.as_str(), module, name)
    }

    /// The local name the export `name` of `module`, a module of `package`, is imported
    /// under, recording the import.
    fn import_export(&mut self, package: &str, module: String, name: String) -> String {
        let local = import_alias(package, &module, &name);
        self.imports
            .entry((package.to_string(), module))
            .or_default()
            .insert(name);
        local
    }

    /// The name the function of an instance's member is called by in this module: its own
    /// when this module declares the instance, otherwise the import of the module that does.
    fn instance_member(&mut self, member: &ir::InstanceMember) -> String {
        let exported = instance_member_name(&member.class, &member.head, &member.member);

        if member.module == self.module {
            exported
        } else {
            self.import_export(
                member.module.package().as_str(),
                member.module.name().as_str().to_string(),
                exported,
            )
        }
    }

    /// The name and the arity of this module's `index`th specialisation, when it has one.
    fn specialisation(&self, index: usize) -> Option<(String, usize)> {
        self.specialisations.get(index).cloned()
    }

    /// A reference to a specialisation this module does not hold: refused, like one that
    /// was never resolved.
    fn unspecialised(&mut self, name: &str, span: NodeSpan) -> String {
        self.errors.push(Error::Unspecialised {
            declaration: self.declaration.clone().unwrap_or_else(|| Name::new("")),
            name: Name::new(name),
            span,
        });
        String::new()
    }

    /// An application spine: a direct call up to the node the IR marks saturated, or up to
    /// the last parameter of a `let`-bound function, which the IR does not mark, if there is
    /// one, then one call per remaining argument.
    fn application(&mut self, term: &TypedTerm) -> String {
        let mut arguments = Vec::new();
        let mut head = term;
        while let TypedTermKind::Apply {
            fun,
            arg,
            saturation,
            ..
        } = &head.kind
        {
            arguments.push((arg.as_ref(), *saturation));
            head = fun;
        }
        arguments.reverse();

        let saturated = arguments
            .iter()
            .position(|(_, saturation)| *saturation == Saturation::Saturated)
            .or_else(|| {
                let arity = self.local_arity(head)?;
                (arity <= arguments.len()).then_some(arity - 1)
            });

        // Evaluated in the order written: the function, then each argument.
        let (mut callee, rest) = match (&head.kind, saturated) {
            (TypedTermKind::Identifier { reference, context }, Some(last)) => {
                self.refuse_obligations(reference, context, head.span);
                match &reference.kind {
                    ReferenceKind::Specialised(index) => match self.specialisation(*index) {
                        Some((local, _)) => {
                            let supplied = self.arguments(&arguments[..=last]);
                            (
                                format!("{}({})", local, supplied.join(", ")),
                                &arguments[last + 1..],
                            )
                        }
                        None => (
                            self.unspecialised(&reference.name, head.span),
                            &arguments[..],
                        ),
                    },
                    ReferenceKind::InstanceMember(member) => {
                        let local = self.instance_member(member);
                        let supplied = self.arguments(&arguments[..=last]);
                        (
                            format!("{}({})", local, supplied.join(", ")),
                            &arguments[last + 1..],
                        )
                    }
                    ReferenceKind::TopLevel(qname) => {
                        let local = self.top_level(&qname.unqualified_name());
                        let supplied = self.arguments(&arguments[..=last]);
                        (
                            format!("{}({})", local, supplied.join(", ")),
                            &arguments[last + 1..],
                        )
                    }
                    ReferenceKind::Local => {
                        self.read.insert(reference.name.clone());
                        let supplied = self.arguments(&arguments[..=last]);
                        (
                            format!("{}({})", mangle(&reference.name), supplied.join(", ")),
                            &arguments[last + 1..],
                        )
                    }
                    ReferenceKind::Foreign(qname, package, _) => {
                        let local = self.import(qname, package);
                        let supplied = self.arguments(&arguments[..=last]);
                        (
                            format!("{}({})", local, supplied.join(", ")),
                            &arguments[last + 1..],
                        )
                    }
                    ReferenceKind::Constructor(ctor) => {
                        let supplied = self.arguments(&arguments[..=last]);
                        let fields: Vec<String> = supplied;
                        (tagged(&ctor.name, fields), &arguments[last + 1..])
                    }
                }
            }
            _ => (self.operand(head), &arguments[..]),
        };

        for (argument, _) in rest {
            let argument = self.expression(argument);
            callee = format!("{}({})", callee, argument);
        }

        callee
    }

    /// How many parameters the `let`-bound function `term` names takes, when it names one.
    /// Never nought.
    fn local_arity(&self, term: &TypedTerm) -> Option<usize> {
        match &term.kind {
            TypedTermKind::Identifier { reference, .. }
                if reference.kind == ReferenceKind::Local =>
            {
                self.locals.get(&reference.name).copied().flatten()
            }
            _ => None,
        }
    }

    fn arguments(&mut self, arguments: &[(&TypedTerm, Saturation)]) -> Vec<String> {
        arguments
            .iter()
            .map(|(argument, _)| self.expression(argument))
            .collect()
    }

    /// A `case … of`, or a parameter written as a pattern — the IR's single-branch
    /// match on it ([`ir::CaseForm::Parameter`], [`ir::CaseForm::LambdaParameter`]), which
    /// lowers and emits the same way.
    /// See this module's doc comment, "A `case`", for the shape.
    ///
    /// `scrutinee` is evaluated exactly once — bound to `$scrutinee` before the tree is
    /// walked — never once per test, which is what a decision tree built by
    /// [`decision_tree`] wants: [Order of
    /// evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#order-of-evaluation).
    ///
    /// `form` says whether the source wrote a `case … of` or a parameter pattern
    /// ([`ir::CaseForm`]) and reaches [`abort_description`] unchanged, so a
    /// [`Decision::Fail`] this tree needs describes itself in the vocabulary the source
    /// actually used.
    ///
    /// Mutation-checked by re-emitting `self.expression(scrutinee)` at every
    /// [`Decision::Test`] instead of binding it once: a `case` whose scrutinee is a call
    /// then contains that call's text more than once.
    fn case_expression(
        &mut self,
        scrutinee: &TypedTerm,
        branches: &[(ir::TermPattern, Box<TypedTerm>)],
        form: CaseForm,
    ) -> String {
        // A constructor that did not resolve has no case to test for, so the tree is not
        // built at all.
        if let Some(hole) = branches
            .iter()
            .find_map(|(pattern, _)| pattern_hole(pattern))
        {
            return self.unsupported(Construct::Hole, hole);
        }

        let declaration = self.declaration.clone().unwrap_or_else(|| Name::new(""));
        let tree = decision_tree(&scrutinee.tpe, branches, &declaration);
        let scrutinee_expr = self.expression(scrutinee);
        let body = self.decision(&tree, None, "$scrutinee", 1, form, false);

        format!(
            "(() => {{\n  const $scrutinee = {};\n{}\n}})()",
            scrutinee_expr, body
        )
    }

    /// A `case … of` in tail position of a function that loops, holding a marked call, as
    /// the statements [`Emitter::tail`] returns: the same tree [`Emitter::case_expression`]
    /// walks, in a block of its own at `depth`, with each leaf's body emitted by
    /// [`Emitter::tail`] in place of a `return` of an expression. There is no arrow function
    /// for a `continue` to cross, which is why this and not `case_expression` is what a
    /// `case` on the path to a marked call is emitted by.
    ///
    /// The block is what scopes `$scrutinee`: a leaf of an enclosing `case` may itself hold
    /// this one, and its own `const $scrutinee` would otherwise share a scope with the
    /// bindings above it, which read the outer one.
    fn case_statements(
        &mut self,
        scrutinee: &TypedTerm,
        branches: &[(ir::TermPattern, Box<TypedTerm>)],
        form: CaseForm,
        depth: usize,
    ) -> String {
        if let Some(hole) = branches
            .iter()
            .find_map(|(pattern, _)| pattern_hole(pattern))
        {
            return self.unsupported(Construct::Hole, hole);
        }

        let pad = "  ".repeat(depth);
        let declaration = self.declaration.clone().unwrap_or_else(|| Name::new(""));
        let tree = decision_tree(&scrutinee.tpe, branches, &declaration);
        let scrutinee_expr = self.expression(scrutinee);
        let body = self.decision(&tree, None, "$scrutinee", depth + 1, form, true);

        format!(
            "{pad}{{\n{pad}  const $scrutinee = {};\n{}\n{pad}}}",
            scrutinee_expr,
            body,
            pad = pad
        )
    }

    /// One [`Decision`] node as the statements of an `if`/`else` chain, each line
    /// indented `depth` levels of two spaces — the body of [`case_expression`]'s
    /// immediately invoked function. `root` is the name the scrutinee is bound to,
    /// which [`occurrence_expr`] reads a test's or a binding's value off; `form` is
    /// passed through unchanged to [`abort_description`]. `tail` says that the tree is the
    /// statements of a declaration's loop ([`Emitter::case_statements`]): a leaf's body is then
    /// emitted by [`Emitter::tail`], which is what [`Emitter::returned`] makes of a body that
    /// holds no marked call, the text this emits with `tail` false.
    ///
    /// Whatever tree this is first called with, every path through the statements ends in a
    /// `return`, or in a marked call's `continue`, and none runs off their end.
    ///
    /// A [`Decision::Test`] nests: its `matched` and `default` are each a full
    /// [`Decision`] emitted one level deeper, so a chain of tests on the scrutinee comes
    /// out as `if`s nested in one another's `else`, never merged or reordered — the
    /// order [Conditional
    /// evaluation](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#conditional-evaluation)
    /// tries branches in. A [`Decision::Leaf`] declares its bindings as `const`s, each
    /// read off `root` by [`occurrence_expr`], ahead of a `return` of its body — all of
    /// it inside its own block, so a binding never shares a scope with the
    /// `$scrutinee` line above it. Sharing that scope is observable: a binding may name
    /// anything the pattern it comes from could ([Variable
    /// patterns](https://francois.monniot.eu/zelkova-lang/spec/patterns.html#variable-patterns) lets one repeat a
    /// name already in scope), and a `const` anywhere in a block puts every reference to
    /// that name earlier in the *same* block in its temporal dead zone — so without the
    /// leaf's own block, a scrutinee expression that happens to read a name a leaf also
    /// binds would throw `ReferenceError` before ever reaching the leaf. A
    /// [`Decision::Fail`] returns the runtime's `$abort`, importing it the way `$curry`
    /// is imported; it carries no binding, so it needs no block of its own.
    ///
    /// A [`Decision::Shared`] is its `branch` and, after it, its `fallback`: a
    /// [`Decision::Fallback`] is no `else` at all, so a failed test runs off the end of the
    /// `if`s to the statement that follows them, which nothing else reaches, since the
    /// branch's leaf does not run off its own. The fallback is therefore written once, with
    /// no function to call and no label to name, and a `continue` in either half still
    /// reaches the declaration's loop. The exception is a fallback of one name or literal
    /// other than a `String` ([`is_atomic`]), short enough to repeat: that one is written in each
    /// `else`, and `atom` carries it down from the `Shared` to its `Fallback`s.
    fn decision(
        &mut self,
        tree: &Decision,
        atom: Option<&Decision>,
        root: &str,
        depth: usize,
        form: CaseForm,
        tail: bool,
    ) -> String {
        let pad = "  ".repeat(depth);

        match tree {
            Decision::Test {
                scrutinee,
                outcome,
                matched,
                default,
            } => {
                let condition = test_condition(root, scrutinee, outcome);
                let matched = self.decision(matched, atom, root, depth + 1, form, tail);
                let test = format!("{pad}if ({condition}) {{\n{matched}\n{pad}}}");
                let default = match (&**default, atom) {
                    (Decision::Fallback, None) => return test,
                    (Decision::Fallback, Some(atom)) => atom,
                    (default, _) => default,
                };
                let default = self.decision(default, None, root, depth + 1, form, tail);
                format!("{test} else {{\n{default}\n{pad}}}")
            }
            Decision::Shared { branch, fallback } if is_atomic(fallback) => {
                self.decision(branch, Some(fallback), root, depth, form, tail)
            }
            Decision::Shared { branch, fallback } => {
                let branch = self.decision(branch, None, root, depth, form, tail);
                let fallback = self.decision(fallback, None, root, depth, form, tail);
                format!("{branch}\n{fallback}")
            }
            // The `default` of a `Test`, which reads it above, and nothing else is one.
            Decision::Fallback => String::new(),
            Decision::Leaf { bindings, body } => {
                let inner_pad = "  ".repeat(depth + 1);
                let mut lines: Vec<String> = bindings
                    .iter()
                    .map(|binding| {
                        format!(
                            "{}const {} = {};",
                            inner_pad,
                            mangle(&binding.name),
                            occurrence_expr(root, &binding.occurrence)
                        )
                    })
                    .collect();
                let names = bindings
                    .iter()
                    .map(|binding| (binding.name.clone(), None))
                    .collect();
                lines.push(self.scoped(names, |emitter| {
                    if tail {
                        emitter.tail(body, depth + 1)
                    } else {
                        emitter.returned(body, depth + 1)
                    }
                }));
                format!("{pad}{{\n{}\n{pad}}}", lines.join("\n"), pad = pad)
            }
            Decision::Fail { declaration } => {
                self.runtime.insert("$abort");
                format!(
                    "{}return $abort({});",
                    pad,
                    abort_description(declaration, form)
                )
            }
        }
    }
}

/// Whether `tree` is one leaf that binds nothing and whose body is one name or literal: a
/// fallback that adds next to nothing when it is repeated, since it holds no `case` whose own
/// text a copy would repeat. A `String` literal is not one, since it can be of any length.
fn is_atomic(tree: &Decision) -> bool {
    let Decision::Leaf { bindings, body } = tree else {
        return false;
    };
    bindings.is_empty()
        && matches!(
            body.kind,
            TypedTermKind::Int(_)
                | TypedTermKind::Float(_)
                | TypedTermKind::Char(_)
                | TypedTermKind::Unit
                | TypedTermKind::Identifier { .. }
        )
}

/// The name of the temporary the `position`th new argument of a marked call is evaluated
/// into: `$next0`, `$next1`, …. See [`mangle`] for why it cannot meet another name.
fn next_argument(position: usize) -> String {
    format!("$next{}", position)
}

/// The name the `position`th parameter of a looping function goes by when the body holds a
/// lambda: `$loop0`, `$loop1`, …. See [`Emitter::binding`] for what it is for and [`mangle`]
/// for why it cannot meet another name.
fn loop_parameter(position: usize) -> String {
    format!("$loop{}", position)
}

/// Whether `term` holds a function value written as one, an [`ir::TypedTermKind::Fun`], at
/// any depth.
fn holds_lambda(term: &TypedTerm) -> bool {
    let any_field =
        |fields: &[ir::Field<TypedTerm>]| fields.iter().any(|field| holds_lambda(&field.value));

    match &term.kind {
        TypedTermKind::Fun { .. } => true,
        TypedTermKind::Int(_)
        | TypedTermKind::Float(_)
        | TypedTermKind::Char(_)
        | TypedTermKind::String(_)
        | TypedTermKind::Unit
        | TypedTermKind::Hole
        | TypedTermKind::Identifier { .. }
        | TypedTermKind::Accessor { .. } => false,
        TypedTermKind::Apply { fun, arg, .. } => holds_lambda(fun) || holds_lambda(arg),
        TypedTermKind::If {
            cond,
            true_branch,
            false_branch,
        } => holds_lambda(cond) || holds_lambda(true_branch) || holds_lambda(false_branch),
        TypedTermKind::Case {
            scrutinee,
            branches,
            ..
        } => holds_lambda(scrutinee) || branches.iter().any(|(_, body)| holds_lambda(body)),
        TypedTermKind::Let { groups, body } => {
            groups
                .iter()
                .flatten()
                .any(|binding| holds_lambda(&binding.value))
                || holds_lambda(body)
        }
        TypedTermKind::Tuple(tuple) => tuple.iter().any(holds_lambda),
        TypedTermKind::Record(fields) => any_field(fields),
        TypedTermKind::Update { record, fields } => holds_lambda(record) || any_field(fields),
        TypedTermKind::Access { record, .. } => holds_lambda(record),
    }
}

/// Whether `term`, in tail position, holds a call the IR marks `self_tail_call`. The mark is
/// only ever set in tail position, which is reached from the body through an `if`'s arms, a
/// `case`'s branch bodies and the expression after `in` of a `let`, so those are the positions
/// read here. The body of a function a `let` binds can hold a mark too, and is not one of them:
/// [`Emitter::let_statements`] asks about it on its own.
fn has_tail_call(term: &TypedTerm) -> bool {
    match &term.kind {
        TypedTermKind::Apply { self_tail_call, .. } => *self_tail_call,
        TypedTermKind::If {
            true_branch,
            false_branch,
            ..
        } => has_tail_call(true_branch) || has_tail_call(false_branch),
        TypedTermKind::Case { branches, .. } => {
            branches.iter().any(|(_, body)| has_tail_call(body))
        }
        TypedTermKind::Let { body, .. } => has_tail_call(body),
        _ => false,
    }
}

/// Whether `term`, the body of the function a `let` binds to `name` or a part of it in tail
/// position, holds a marked call that is of that function, written on the path or in the body
/// of a function taking nothing that the path jumps to.
fn calls_itself(term: &TypedTerm, name: &str) -> bool {
    marked_locals(term).contains(name)
}

/// The `let`-bound functions from around `term` that its marked calls name, in the positions
/// [`has_tail_call`] reads. A marked call of a function taking nothing that `term` binds is a
/// jump, and stands for the marked calls of that function's body. A name `term` binds again
/// is another function, so its calls are left out.
fn marked_locals(term: &TypedTerm) -> BTreeSet<&str> {
    match &term.kind {
        TypedTermKind::Apply {
            fun,
            self_tail_call: true,
            ..
        } => {
            let mut head = fun;
            while let TypedTermKind::Apply { fun, .. } = &head.kind {
                head = fun;
            }
            match &head.kind {
                TypedTermKind::Identifier { reference, .. }
                    if reference.kind == ReferenceKind::Local =>
                {
                    BTreeSet::from([reference.name.as_str()])
                }
                _ => BTreeSet::new(),
            }
        }
        TypedTermKind::If {
            true_branch,
            false_branch,
            ..
        } => {
            let mut names = marked_locals(true_branch);
            names.extend(marked_locals(false_branch));
            names
        }
        // A pattern that binds a name leaves no call of it marked in its branch.
        TypedTermKind::Case { branches, .. } => branches
            .iter()
            .flat_map(|(_, body)| marked_locals(body))
            .collect(),
        TypedTermKind::Let { groups, body } => {
            let mut names = marked_locals(body);
            let bindings: Vec<&TypedLetTerm> = groups.iter().flatten().collect();
            if let [binding] = bindings.as_slice()
                && names.contains(binding.binder.name.as_str())
            {
                let (parameters, value) = local_function(&binding.value);
                if parameters == ["_"] {
                    names.extend(marked_locals(value));
                }
            }
            for binding in bindings {
                names.remove(binding.binder.name.as_str());
            }
            names
        }
        _ => BTreeSet::new(),
    }
}

/// The condition a [`Decision::Test`] compiles to: an equality check against the value
/// [`occurrence_expr`] reads off `root`. A constructor is tested by its `$` field — a
/// `Bool`'s constructors never reach here, since `typer::translate_pattern` turns
/// `True`/`False` into an [`Outcome::Literal`] — and a literal by the value itself,
/// which is also how a `case` on a `Bool` tests it (see this module's doc comment,
/// "Representations"). A record is never tested: it has one shape, so a record pattern
/// reaches here only through the tests of its entries.
fn test_condition(root: &str, occurrence: &Occurrence, outcome: &Outcome) -> String {
    let value = occurrence_expr(root, occurrence);

    match outcome {
        Outcome::Literal(LiteralValue::Bool(b)) => format!("{} === {}", value, b),
        Outcome::Literal(LiteralValue::Int(i)) => format!("{} === {}n", value, i),
        // `===` on two numbers is IEEE 754's equality, which is what a `Float` pattern
        // asks for (docs/spec/evaluation-semantics.md#what-structural-equality-computes):
        // `0 === -0` holds and `NaN === NaN` does not.
        Outcome::Literal(LiteralValue::Float(f)) => format!("{} === {}", value, float_literal(*f)),
        Outcome::Literal(LiteralValue::Char(c)) => format!("{} === {}", value, char_literal(*c)),
        Outcome::Literal(LiteralValue::String(s)) => format!("{} === {}", value, string_literal(s)),
        Outcome::Constructor(ctor) => format!("{}.$ === \"{}\"", value, ctor.name.as_str()),
    }
}

/// The JavaScript expression reading the value at `occurrence` off `root`, the name the
/// scrutinee is bound to: a constructor argument is a field ([`field`], the same one
/// [`tagged`] builds an object under), a tuple element an index and a record's field a
/// property read by its label ([`property`]) — the representations [A union crosses as a
/// tagged value](https://francois.monniot.eu/zelkova-lang/spec/interop.html#a-union-crosses-as-a-tagged-value) gives the
/// first two and *Representations* the third.
fn occurrence_expr(root: &str, occurrence: &Occurrence) -> String {
    match occurrence {
        Occurrence::Root => root.to_string(),
        Occurrence::At(base, step) => {
            let base = occurrence_expr(root, base);
            match step {
                Step::ConstructorArgument(index) => format!("{}.{}", base, field(*index)),
                Step::TupleElement(index) => format!("{}[{}]", base, index),
                Step::Field(label) => format!("{}{}", base, property(label.as_str())),
            }
        }
    }
}

/// The statements of an `unsafe` facade's forwarding function that call its companion:
/// `call`, with what it returns bound to `binding` when there is a result to check, inside
/// a `try` whose `catch` is the runtime's `$abort`, naming `export` — module and value —
/// and carrying the thrown error's own message when it is an `Error`, and saying it is not
/// one when it is not.
///
/// Only the call is inside the `try`. The check of its result is after it, so the `$abort`
/// that check calls is never one this `catch` sees. The `catch` never converts a thrown
/// value to a string unless it is an `Error`, whose `message` it appends: a value with no
/// string form of its own (an object with no prototype, a `Symbol`) is named by what it is
/// not.
///
/// Only a function's call is guarded: a facade constant is the companion's exported value
/// itself, with no call for forwarding code to make, so nothing of the constant's
/// companion is run by it.
fn guarded_call(call: &str, binding: Option<&str>, export: &str) -> String {
    let (declaration, statement) = match binding {
        Some(binding) => (
            format!("  let {};\n", binding),
            format!("{} = {};", binding, call),
        ),
        None => (String::new(), format!("{};", call)),
    };
    let description = format!(
        "{} + ($thrown instanceof Error ? \": \" + $thrown.message : \" a value that is not an `Error`\")",
        string_literal(&format!("`{}`'s companion threw", export))
    );
    format!(
        "{}  try {{\n    {}\n  }} catch ($thrown) {{\n    return $abort({});\n  }}",
        declaration, statement, description
    )
}

/// The description a [`Decision::Fail`]'s `$abort` call carries: which declaration's
/// `case` — or, for [`CaseForm::Clauses`], clauses, and for [`CaseForm::Parameter`] and
/// [`CaseForm::LambdaParameter`], parameter pattern — matched no branch.
/// [Coverage is checked](https://francois.monniot.eu/zelkova-lang/spec/evaluation-semantics.html#two-outcomes) for a `case`
/// and for a declaration's clauses, and a lambda's parameter is irrefutable, so nothing
/// reaches that leaf; it is emitted after the last test all the same, and reaching it
/// aborts rather than falling through to `undefined`. `form` keeps the message in the
/// vocabulary the source actually used: a parameter written as a pattern has no `case`
/// for the message to name.
fn abort_description(declaration: &Name, form: CaseForm) -> String {
    match form {
        CaseForm::Expression => {
            format!("\"`{}`'s case matched no branch\"", declaration.as_str())
        }
        CaseForm::Clauses => {
            format!("\"`{}`'s clauses matched no value\"", declaration.as_str())
        }
        CaseForm::Parameter => format!(
            "\"`{}`'s parameter pattern matched no branch\"",
            declaration.as_str()
        ),
        CaseForm::LambdaParameter => format!(
            "\"a lambda's parameter pattern in `{}` matched no value\"",
            declaration.as_str()
        ),
        // `Emitter::destructured` reads a variable's part without a test, so no tree of a
        // destructuring binding is emitted and nothing asks for this one.
        CaseForm::Destructure => format!(
            "\"`{}`'s `let` pattern matched no value\"",
            declaration.as_str()
        ),
    }
}

/// Where `pattern` holds an [`ir::TermPatternKind::Hole`], at any depth, when it holds
/// one: the outermost, leftmost one's span.
fn pattern_hole(pattern: &ir::TermPattern) -> Option<NodeSpan> {
    match &pattern.kind {
        ir::TermPatternKind::Hole { .. } => Some(pattern.span),
        ir::TermPatternKind::Constructor { args, .. } => {
            args.iter().find_map(|arg| pattern_hole(&arg.pattern))
        }
        ir::TermPatternKind::Tuple { elements } => elements
            .iter()
            .find_map(|element| pattern_hole(&element.pattern)),
        ir::TermPatternKind::Record { fields } => fields
            .iter()
            .find_map(|field| pattern_hole(&field.value.pattern)),
        ir::TermPatternKind::Anything
        | ir::TermPatternKind::Bind(_)
        | ir::TermPatternKind::Literal { .. }
        | ir::TermPatternKind::Unit => None,
    }
}

/// The tagged object a constructor builds, each argument in the field [`field`] names
/// for its position.
fn tagged(name: &Name, arguments: Vec<String>) -> String {
    let mut fields = vec![format!("$: \"{}\"", name.as_str())];
    fields.extend(
        arguments
            .into_iter()
            .enumerate()
            .map(|(index, argument)| format!("{}: {}", field(index), argument)),
    );
    format!("{{{}}}", fields.join(", "))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A marked call starts the loop again only where it is of the function the loop is of.
    /// The `tail` pass marks nothing else in a loop, so no source reaches the other case, and
    /// the term is built by hand.
    ///
    /// Mutation-checked by comparing `loop_function` for a local head only, in
    /// `Emitter::tail_call`: the call of the declaration is a `continue`.
    #[test]
    fn a_marked_call_of_another_function_is_not_a_continue() {
        let term = |kind| TypedTerm {
            span: NodeSpan::none(),
            tpe: Type::Unit,
            kind,
        };
        let call = |name: &str, kind: ReferenceKind| {
            let head = term(TypedTermKind::Identifier {
                reference: ir::Reference {
                    name: name.to_owned(),
                    kind,
                },
                context: Vec::new(),
            });
            term(TypedTermKind::Apply {
                fun: Box::new(head),
                arg: Box::new(term(TypedTermKind::Unit)),
                saturation: Saturation::Saturated,
                self_tail_call: true,
                form: canonical::ApplyForm::Call,
            })
        };
        let test = module("test-project", "Test");
        let mut emitter = Emitter {
            arities: HashMap::new(),
            specialisations: Vec::new(),
            runtime: BTreeSet::new(),
            imports: BTreeMap::new(),
            module: test.clone(),
            imported_constructors: BTreeMap::new(),
            errors: Vec::new(),
            declaration: None,
            loop_parameters: 1,
            loop_function: Some("go".to_owned()),
            labels: Vec::new(),
            read: BTreeSet::new(),
            locals: HashMap::new(),
            hidden: BTreeSet::new(),
        };
        let top = ReferenceKind::TopLevel(test.qualify_name(&Name::new("count")));

        let own = emitter.tail_call(&call("go", ReferenceKind::Local), 0);
        assert!(own.ends_with("continue;"), "got: {}", own);

        let declaration = emitter.tail_call(&call("count", top), 0);
        assert_eq!(declaration, "return count(undefined);");

        let another = emitter.tail_call(&call("other", ReferenceKind::Local), 0);
        assert_eq!(another, "return other(undefined);");
    }

    /// A reserved word is renamed and a name that merely starts with one is not.
    #[test]
    fn only_a_reserved_word_is_renamed() {
        assert_eq!(mangle("class"), "$class");
        assert_eq!(mangle("classy"), "classy");
        assert_eq!(mangle("eval"), "$eval");
        assert_eq!(mangle("curry"), "curry");
    }

    /// A value import and a hoisted constructor are named by the package, the module and
    /// the name, the package spelled with `_` for each `-`.
    ///
    /// Mutation-checked by leaving `-` as it is in `package_segment`: the names then hold
    /// a `-`, which no JavaScript identifier can, and the test goes red.
    #[test]
    fn a_local_name_carries_its_package() {
        assert_eq!(
            imported("zelkova-core", "Maybe", "withDefault"),
            "zelkova_core$Maybe$withDefault"
        );
        assert_eq!(
            hoisted(
                &QualName::in_module(
                    zelkova_compiler::PackageName::new("acme-widgets").unwrap(),
                    "Page.Size",
                    "Size"
                ),
                &Name::new("Small")
            ),
            "$acme_widgets$Page$Size$Small"
        );
    }

    fn class_in(package: &str, module: &str, name: &str) -> QualName {
        QualName::in_module(
            zelkova_compiler::PackageName::new(package).unwrap(),
            module,
            name,
        )
    }

    /// An instance's member is named by its class, its head and its own name, in full, and
    /// by nothing a source file can spell: two members of one class at two heads, of two classes
    /// at one head, or at heads that differ only in package or in the segments of a module name
    /// each get a name of their own, and a tuple's or `()`'s cannot be a declared type's.
    ///
    /// Mutation-checked by leaving the head's package out of `instance_member_name`: the two heads
    /// that differ only in it are one name.
    #[test]
    fn an_instance_member_is_named_by_its_class_its_head_and_itself() {
        let class = class_in("app", "Classes", "Eq");
        let eq = Name::new("eq");

        assert_eq!(
            instance_member_name(
                &class,
                &HeadName::Type(class_in("app", "App.Colour", "Colour")),
                &eq
            ),
            "$instance$app$Classes$Eq$app$App$Colour$Colour$eq"
        );
        assert_eq!(
            instance_member_name(&class, &HeadName::TwoTuple, &eq),
            "$instance$app$Classes$Eq$tuple2$eq"
        );

        let names: Vec<String> = vec![
            instance_member_name(&class, &HeadName::TwoTuple, &eq),
            instance_member_name(&class, &HeadName::ThreeTuple, &eq),
            instance_member_name(&class, &HeadName::Unit, &eq),
            instance_member_name(&class, &HeadName::Unit, &Name::new("other")),
            instance_member_name(&class_in("app", "Classes", "Ord"), &HeadName::Unit, &eq),
            // A package called `unit` and a head that is `()`.
            instance_member_name(&class, &HeadName::Type(class_in("unit", "M", "T")), &eq),
            instance_member_name(&class, &HeadName::Type(class_in("other", "M", "T")), &eq),
            instance_member_name(&class, &HeadName::Type(class_in("other", "M.N", "T")), &eq),
            instance_member_name(&class, &HeadName::Type(class_in("other", "M", "N")), &eq),
        ];
        let distinct: BTreeSet<&String> = names.iter().collect();
        assert_eq!(distinct.len(), names.len(), "{:?}", names);
        assert!(names.iter().all(|name| name.starts_with(INSTANCE_PREFIX)));
    }

    /// A specialisation is named for its place in the module and the declaration, and an
    /// instance's function is imported under the name it is exported as, where any other value is
    /// imported under one built from its package and module.
    #[test]
    fn a_specialisation_and_an_instances_function_are_named_apart_from_every_import() {
        assert_eq!(specialisation_name(3, &Name::new("min")), "$spec$3$min");
        assert_eq!(import_alias("app", "Lib", "helper"), "app$Lib$helper");
        assert_eq!(
            import_alias("app", "Lib", "$instance$app$Lib$Eq$unit$eq"),
            "$instance$app$Lib$Eq$unit$eq"
        );
    }

    /// A label is written bare when it is a plain ASCII identifier — a reserved word and a
    /// name every object inherits included — and as a string literal otherwise; `__proto__`
    /// is a computed key in an object literal, where a bare one would set the prototype.
    ///
    /// Mutation-checked by dropping the `label != "__proto__"` test from
    /// `is_bare_property`: `key("__proto__")` is then `__proto__` and the test goes red.
    #[test]
    fn a_label_is_bare_only_when_it_is_a_plain_identifier() {
        assert_eq!(
            (key("class"), property("class")),
            ("class".into(), ".class".into())
        );
        assert_eq!(
            (key("toString"), property("toString")),
            ("toString".into(), ".toString".into())
        );
        assert_eq!((key("a_1"), property("a_1")), ("a_1".into(), ".a_1".into()));
        assert_eq!(
            (key("café"), property("café")),
            ("\"café\"".into(), "[\"café\"]".into())
        );
        assert_eq!(
            (key("__proto__"), property("__proto__")),
            ("[\"__proto__\"]".into(), "[\"__proto__\"]".into())
        );
    }

    /// The fields continue past `z` without reusing a name.
    #[test]
    fn fields_continue_past_the_alphabet() {
        assert_eq!(field(0), "a");
        assert_eq!(field(2), "c");
        assert_eq!(field(25), "z");
        assert_eq!(field(26), "aa");
        assert_eq!(field(27), "ab");

        let names: BTreeSet<String> = (0..1000).map(field).collect();
        assert_eq!(names.len(), 1000);
    }

    fn module(package: &str, name: &str) -> ModuleName {
        ModuleName::new(
            zelkova_compiler::PackageName::new(package).unwrap(),
            Name::new(name),
        )
    }

    /// A module one directory down reaches a module of its own package and the runtime by
    /// climbing one more level than a top-level module does.
    #[test]
    fn a_specifier_climbs_out_of_the_importers_directory() {
        assert_eq!(
            module_specifier(&module("app", "Test"), "app", &Name::new("Js.Basics")),
            "./Js/Basics.mjs"
        );
        assert_eq!(
            module_specifier(&module("app", "Js.Basics"), "app", &Name::new("Maybe")),
            "../Maybe.mjs"
        );
        assert_eq!(runtime_specifier(&Name::new("Test")), "../zelkova.mjs");
        assert_eq!(
            runtime_specifier(&Name::new("Js.Basics")),
            "../../zelkova.mjs"
        );
    }

    /// A module of another package is reached in that package's sibling directory, by
    /// climbing out of the importer's own package directory first.
    ///
    /// Mutation-checked by dropping the package comparison in `module_specifier`, so
    /// every import is built as if it were within one package: both assertions go red.
    #[test]
    fn a_specifier_across_packages_reaches_a_sibling_directory() {
        assert_eq!(
            module_specifier(&module("app", "Test"), "zelkova-core", &Name::new("Maybe")),
            "../zelkova-core/Maybe.mjs"
        );
        assert_eq!(
            module_specifier(
                &module("app", "Page.Home"),
                "zelkova-core",
                &Name::new("Js.Basics")
            ),
            "../../zelkova-core/Js/Basics.mjs"
        );
    }

    /// A facade's companion is written beside it under a name no module's file can
    /// have, and the facade imports it by that name.
    #[test]
    fn a_companion_is_written_and_imported_beside_its_facade() {
        let name = Name::new("Js.Basics");
        assert_eq!(module_file(&name), PathBuf::from("Js/Basics.mjs"));
        assert_eq!(
            companion_file(&name),
            PathBuf::from("Js/Basics.companion.mjs")
        );
        assert_eq!(companion_specifier(&name), "./Basics.companion.mjs");
    }

    /// A test companion's source-relative import of the companion it checks climbs out
    /// of `tests/` and into `src/`, and becomes the path between the two companions'
    /// files in the build — at any depth of either module.
    #[test]
    fn a_test_companion_imports_its_target_by_the_build_path() {
        assert_eq!(
            test_companion_import(&Name::new("Js.BasicsChecks"), &Name::new("Js.Basics")),
            (
                "../../src/Js/Basics.mjs".to_string(),
                "../Js/Basics.companion.mjs".to_string()
            )
        );
        assert_eq!(
            test_companion_import(&Name::new("PrimChecks"), &Name::new("Core.Prim")),
            (
                "../src/Core/Prim.mjs".to_string(),
                "./Core/Prim.companion.mjs".to_string()
            )
        );
    }

    /// Both quotes are rewritten, and a specifier inside a longer string or a template
    /// literal is not.
    #[test]
    fn an_import_is_rewritten_only_where_a_whole_literal_spells_it() {
        let imports = vec![("../src/A.mjs".to_string(), "./A.companion.mjs".to_string())];
        let text = "import { a } from '../src/A.mjs';\n\
                    import { b } from \"../src/A.mjs\";\n\
                    const c = '../src/A.mjs.bak';\n\
                    const d = `../src/A.mjs`;\n";
        assert_eq!(
            rewrite_imports(text, &imports),
            "import { a } from './A.companion.mjs';\n\
             import { b } from \"./A.companion.mjs\";\n\
             const c = '../src/A.mjs.bak';\n\
             const d = `../src/A.mjs`;\n"
        );
    }

    /// A literal reaching the companion of a facade of `src/` by any spelling but the one
    /// the build rewrites is reported, with the spelling to use; the rewritten spelling,
    /// a literal reaching no facade's companion, and one that leaves the package are not.
    ///
    /// Mutation-checked by making `unrewritten_test_companion_imports` skip the
    /// `literal != expected` comparison (reporting nothing): the first assertion goes red;
    /// by accepting any module name in the `targets` lookup (reporting `Js.Other` too): the second
    /// does; by dropping the `seen` check: the last `import` line, which repeats a literal
    /// already reported, adds a second error; by dropping the backslash arm of
    /// `string_literals`: the `it\'s` line pairs its quotes wrongly and swallows its literal. The
    /// comment line, `./././../../src/Js/Basics.mjs`, pins that a literal in a comment is read as
    /// one.
    #[test]
    fn a_literal_reaching_a_companion_by_another_path_is_reported() {
        let checks = Name::new("Js.BasicsChecks");
        let basics = Name::new("Js.Basics");
        let text = "import { a } from '../../src/Js/Basics.mjs';\n\
                    import { b } from \"./../../src/Js/Basics.mjs\";\n\
                    import { c } from '../Js/../../src/Js/Basics.mjs';\n\
                    // './././../../src/Js/Basics.mjs'\n\
                    const g = 'it\\'s'; import h from \"././../../src/Js/Basics.mjs\"; const j = 'x';\n\
                    import { i } from '../../src/Js/Basics.mjs'; // './../../src/Js/Basics.mjs'\n\
                    const d = '../../../src/Js/Basics.mjs';\n\
                    const e = '../../src/Js/Basics.mjs.bak';\n\
                    const f = 'src/Js/Basics.mjs';\n";
        assert_eq!(
            unrewritten_test_companion_imports(text, &checks, &[&basics]),
            vec![
                Error::UnrewrittenCompanionImport {
                    module: checks.clone(),
                    literal: "./../../src/Js/Basics.mjs".to_string(),
                    target: basics.clone(),
                    expected: "../../src/Js/Basics.mjs".to_string(),
                },
                Error::UnrewrittenCompanionImport {
                    module: checks.clone(),
                    literal: "../Js/../../src/Js/Basics.mjs".to_string(),
                    target: basics.clone(),
                    expected: "../../src/Js/Basics.mjs".to_string(),
                },
                Error::UnrewrittenCompanionImport {
                    module: checks.clone(),
                    literal: "./././../../src/Js/Basics.mjs".to_string(),
                    target: basics.clone(),
                    expected: "../../src/Js/Basics.mjs".to_string(),
                },
                Error::UnrewrittenCompanionImport {
                    module: checks.clone(),
                    literal: "././../../src/Js/Basics.mjs".to_string(),
                    target: basics.clone(),
                    expected: "../../src/Js/Basics.mjs".to_string(),
                },
            ]
        );
        // `Js.Other` is no facade of this package, so naming its file is no concern.
        assert_eq!(
            unrewritten_test_companion_imports(
                "const x = './../../src/Js/Other.mjs';\n",
                &checks,
                &[&basics]
            ),
            vec![]
        );
    }

    #[test]
    fn a_char_is_a_one_character_string() {
        assert_eq!(char_literal('a'), "\"a\"");
        assert_eq!(char_literal('"'), "\"\\\"\"");
        assert_eq!(char_literal('\n'), "\"\\n\"");
        assert_eq!(char_literal('\u{0}'), "\"\\u{0}\"");
    }
}
