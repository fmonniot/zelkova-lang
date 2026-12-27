// What the extension asks of VS Code and of `vscode-languageclient`, both replaced here: no
// VS Code runs in CI. That the client library exports what `extension.js` imports is not
// covered by the stand-ins, and the first test reads its type declarations for that.

const assert = require("node:assert");
const fs = require("node:fs");
const Module = require("node:module");
const path = require("node:path");
const { test } = require("node:test");

function load({ settings = {}, startError } = {}) {
  const seen = { clients: [], warnings: [], stopped: 0 };
  class LanguageClient {
    constructor(id, name, server, options) {
      seen.clients.push({ id, name, server, options });
    }
    async start() {
      if (startError) throw startError;
    }
    async stop() {
      seen.stopped += 1;
    }
  }
  const standIns = {
    vscode: {
      workspace: {
        getConfiguration: (section) => ({ get: (key) => settings[`${section}.${key}`] }),
      },
      window: { showWarningMessage: (message) => seen.warnings.push(message) },
    },
    "vscode-languageclient/node": { LanguageClient },
  };

  const original = Module._load;
  Module._load = (name, ...rest) => standIns[name] ?? original(name, ...rest);
  try {
    const file = require.resolve("../extension.js");
    delete require.cache[file];
    return { extension: require(file), seen };
  } finally {
    Module._load = original;
  }
}

test("the installed client library has a client for node", () => {
  const library = path.dirname(require.resolve("vscode-languageclient/package.json"));
  assert.ok(fs.existsSync(path.join(library, "node.js")));
  const types = fs.readFileSync(path.join(library, "lib/node/main.d.ts"), "utf8");
  assert.match(types, /export declare class LanguageClient /);
});

test("the server is started from the PATH, for files of this language", async () => {
  const { extension, seen } = load();
  await extension.activate();
  assert.strictEqual(seen.clients.length, 1);
  assert.strictEqual(seen.clients[0].server.command, "zelkova-lsp");
  assert.deepStrictEqual(seen.clients[0].options.documentSelector, [
    { scheme: "file", language: "zelkova" },
  ]);
  await extension.deactivate();
  assert.strictEqual(seen.stopped, 1);
});

test("the setting names another server", async () => {
  const { extension, seen } = load({ settings: { "zelkova.server.path": "/opt/lsp" } });
  await extension.activate();
  assert.strictEqual(seen.clients[0].server.command, "/opt/lsp");
});

// The client library starts a server with no directory given in the workspace's.
test("the server is not started in the workspace", async () => {
  const { extension, seen } = load();
  await extension.activate();
  assert.deepStrictEqual(seen.clients[0].server.options, { cwd: path.dirname(__dirname) });
});

test("a server that does not start is explained", async () => {
  const { extension, seen } = load({ startError: new Error("spawn ENOENT") });
  await extension.activate();
  assert.strictEqual(seen.warnings.length, 1);
  assert.match(seen.warnings[0], /spawn ENOENT/);
  await extension.deactivate();
  assert.strictEqual(seen.stopped, 0);
});
