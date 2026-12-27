# Zelkova for VS Code

Syntax highlighting and errors for `.zel` files: a TextMate grammar, and a client that starts
`zelkova-lsp`, the language server.

Highlighting is lexical — the grammar reads one line at a time and never runs the compiler — and
works without the server.

## Install

1. Put the server on the `PATH`, from the root of the repository:

   ```sh
   cargo install --path crates/zelkova-lsp
   ```

   Or build it with `cargo build --release -p zelkova-lsp` and set `zelkova.server.path` in the
   user settings to the full path of `target/release/zelkova-lsp`.

2. Install the extension, in one of two ways:

   - From the folder. `npm ci` fetches the client library, and VS Code finds the extension when
     it is reloaded:

     ```sh
     (cd editors/vscode && npm ci)
     ln -s "$(pwd)/editors/vscode" ~/.vscode/extensions/zelkova-lang.zelkova-0.0.2
     ```

   - From a `.vsix`:

     ```sh
     cd editors/vscode
     npm ci
     npx @vscode/vsce package --allow-missing-repository --skip-license
     code --install-extension zelkova-0.0.2.vsix
     ```

Neither install route has been run against a VS Code build yet.

## Errors

Opening a `.zel` file under the `src/` or `tests/` of a package checks that package, its tests
included, and lists what is found under *Problems*, in every file of the build. The text checked
is the editor's, saved or not. An error that is about no one source, such as one about a
dependency or two modules of one name, is listed on the package's `zelkova.toml`, which is
itself read from disk. A file outside every package is highlighted and not checked.

To try it: open the repository, open `std/core/src/Maybe.zel`, and see that *Problems* stays
empty. Change the last branch of `withDefault` from `default` to `maybe` without saving, and the
word is underlined. Undo, and it clears. *Output: Zelkova* holds the server's log.

## Check the extension

```sh
cd editors/vscode
npm ci
npm test
```

`tests/*.zel` are scope assertions in the format `vscode-tmgrammar-test` reads; CI runs them in
the `javascript` job, with `tests/client.test.js`, which runs `extension.js` against a stand-in
for VS Code. `cargo test --test editor_grammar` checks the grammar's keyword list
against the spec's *Reserved words* block in `docs/spec/lexical-structure.md`.

## What the grammar approximates

- **Soft keywords** are positional. `left`/`right`/`non` after `infix`, `foreign` in
  `module foreign`, `unsafe` before a signature, `derived` alone on an indented line (or
  followed by one member name) and `where` at the end of a `class` or `instance` line are
  keywords; anywhere else they are ordinary identifiers. A line-at-a-time grammar cannot see a
  class or instance body, so `derived` is matched by shape, and a head wrapped over several
  lines does not get its `where` highlighted.
- **`true` and `false`** are ordinary identifiers, as the spec has it.
