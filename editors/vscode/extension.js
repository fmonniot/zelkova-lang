// Starts `zelkova-lsp` when a `.zel` file is opened, and shows what it reports.
//
// `tests/client.test.js` runs this file against stand-ins for `vscode` and for the client
// library, which are only there once an editor and `npm install` have put them there.

const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

let client;

async function activate() {
  const configured = vscode.workspace.getConfiguration("zelkova").get("server.path");
  const command = configured || "zelkova-lsp";

  client = new LanguageClient(
    "zelkova",
    "Zelkova",
    { command },
    { documentSelector: [{ scheme: "file", language: "zelkova" }] },
  );

  try {
    await client.start();
  } catch (error) {
    client = undefined;
    // Highlighting works without the server, so this is said once and nothing else stops.
    vscode.window.showWarningMessage(
      `The Zelkova language server did not start: ${error.message}. ` +
        `"${command}" has to be on the PATH, or set in "zelkova.server.path".`,
    );
  }
}

function deactivate() {
  return client?.stop();
}

module.exports = { activate, deactivate };
