# TOOL-18 · Highlighting cannot tell a constructor from a type

**Sizing:** medium.

**Depends on:** [`TOOL-16`](tool-16.md), for the server keeping the last check. It does not use the
lookup by position: it visits every node.

**Location:** `crates/zelkova-lsp/src/server.rs` — `Server::answer`, `initialize_result`;
`editors/vscode/syntaxes/zelkova.tmLanguage.json`, which goes by case alone;
`crates/zelkova-compiler/src/ir/mod.rs` — `ReferenceKind`, `TermPatternKind`.

**Problem:** an uppercase name can be a type, a constructor, a class or part of a module's name,
and a lowercase one a parameter, a local or a declaration. The grammar reads one line at a time and
sees only the case of the first letter, so it colours each group alike.

**Approach:** answer `textDocument/semanticTokens/full` with one token per name: a constructor as
`enumMember`, a type as `type`, a class as `interface`, a parameter as `parameter`, a local as
`variable`, and a top-level declaration as `function` or `variable` by its arity. A reference's
`ReferenceKind` answers for an expression, and the walk is over the declarations' bodies.

The IR alone does not cover a file: it holds no annotation, no `import`, no `exposing` list, and no
`type`, `class` or `instance` header, and a parameter has no span in it. Whether those come from
the parser's AST, which has a span for most of them, or are left to the grammar is not decided
here. A token has to stay on one line and none may overlap another, which an applied node's span
does not guarantee: only a name's own does.

**Acceptance:** in `crates/zelkova-lsp/tests/server.rs`, the tokens of one module are decoded from
the protocol's relative form and compared whole with a list of (line, character, length, type):
the module uses one name spelled the same as a type and as a constructor (`type Size = Size Int`),
a local that hides a declaration, and a character outside the basic plane, under both position
encodings. The test is mutation-checked by giving every uppercase name one type.

**Found while:** splitting `TOOL-6`, whose first cut was the diagnostics server.
