# SPEC-42 · The spec's tagged blocks are used as a test suite, and no convention says when a chapter needs one

**Sizing:** medium — a convention to write, then an audit of every chapter. Becomes large if
the audit is done in one PR; cut it per chapter (see *Approach*, step 3).

**Location:** [`docs/spec/conventions.md`](../spec/conventions.md) — *The `expect=` vocabulary*
and *Tag every claim the chapter makes*, which say how to tag a block and not whether to write
one; `crates/zelkova-compiler/tests/spec.rs`, the harness that runs every block; and the
chapters under `docs/spec/`, which hold 434 `zel` blocks between them (`modules.md` 62,
`types.md` 52, `type-classes.md` 48, `expressions.md` 44, `layout.md` 39, `patterns.md` 35,
`lexical-structure.md` 35, `records.md` 27, `name-resolution.md` 24,
`evaluation-semantics.md` 21, `declarations.md` 20, `interop.md` 11, `lists.md` 9,
`packages.md` 7).

**Problem:** `conventions.md` says *every* block must carry an `expect=` tag and that
"tag every claim you make" — and says, once, that "none of these words obliges an example".
Nothing says what a block is *for*, so a session that has a rule to state and a harness that
will run anything reaches for the harness. [SPEC-41](https://github.com/fmonniot/zelkova-lang/pull/359)
(sized "one sentence") came back with four complete modules for one rule: an error block, the
same module annotated as an `expect=ok` counterpart, an `exposing (..)` variant that the
compiler rejects through a different arm than the first block, and a class-member case. Each
is defensible alone; together they pin four code paths of `do_exports` in a prose document.
That is a test suite's job, and `crates/zelkova-compiler/tests/canonical.rs` is where it
lives.

Two pressures push the same way, and the ticket does not assume the first is the only one:

- Tickets and a skill ask for blocks. SPEC-41's and [LANG-28](lang-28.md)'s *Acceptance* lines
  both require "a tagged block … which goes red if …", and `write-spec-chapter`'s rule for
  filing a `LANG-` ticket says it must name "the tagged block that goes red when it lands".
  Read together, that is an instruction to add a block per behaviour.
- A block is the only mechanism that keeps a rejection claim honest (*Tag every claim the
  chapter makes*: a red block is what forces whoever changes the diagnostic to update the
  chapter). So fewer blocks has a cost, and the audit has to weigh it rather than cut.

What this ticket has **not** established: how many of the 434 blocks are redundant. The
evidence in hand is one PR. The audit is how that number is found.

**Approach:** the ticket does not pick the criteria; it lays out what the first step has to
decide.

1. **Write down what a block is for**, in `conventions.md`. Candidate rules, not a decision:
   a block demonstrates a rule the prose states, once; a rejected form needs one rejecting
   block, not one per compiler arm that rejects it; an `expect=ok` counterpart is warranted
   only where the prose's rule is about the *difference* (for example, "annotating it makes
   it valid"); a case that exists to pin a compiler code path belongs in
   `crates/*/tests/`, not in a chapter. Decide where the line sits for the *Known gap:* and
   *Not implemented:* blocks, which exist for a different reason and must not be swept up.
2. **Decide what happens to the "red block" requirement** in `write-spec-chapter`'s `LANG-`
   rule and in the tickets that follow it: either an *Acceptance* line may require a test
   under `crates/` instead of a block, or it may still require one block and no more. Either
   is a wording change in that skill.
3. **Audit chapter by chapter**, one PR per chapter or per small group, each recording the
   block count before and after and, for every block removed, where its claim now lives: still
   in prose, covered by a named test under `crates/`, or dropped on purpose. A removed block
   whose claim is only protected by it is a finding, not a deletion.

**Acceptance:** `conventions.md` gains a section stating when a chapter writes a block and
when the check belongs in a crate's `tests/` instead, and `write-spec-chapter`'s `LANG-` rule no
longer reads as asking for a block per behaviour. Each audit PR leaves
`cargo test --test spec` green and `cargo test --workspace` green, and its body lists the
before/after block count for its chapters. For any block removed that pinned a compiler
behaviour, a test in `crates/zelkova-compiler/tests/` asserts it, seen to fail with the
behaviour neutralised.

**Found during:** `SPEC-41`; raised by the maintainer on reading that PR's diff.
