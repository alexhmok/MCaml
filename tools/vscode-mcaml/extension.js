// Starts the MCaml language server (lsp/mcaml_lsp.ml) for .mcaml files.
// Needs `npm install` in this folder (vscode-languageclient) and a built
// server: `dune build` puts it at _build/default/lsp/mcaml_lsp.exe. Set
// "mcaml.server.path" to that file (or put `mcaml_lsp.exe` on PATH).
// Syntax highlighting works without any of this.
const vscode = require("vscode");

let client;

function activate(context) {
  let lc;
  try {
    lc = require("vscode-languageclient/node");
  } catch (e) {
    vscode.window.showWarningMessage(
      "MCaml: language server disabled (run `npm install` in tools/vscode-mcaml).");
    return;
  }
  const cfg = vscode.workspace.getConfiguration("mcaml");
  if (!cfg.get("server.enable", true)) return;
  const command = cfg.get("server.path") || "mcaml_lsp.exe";
  const serverOptions = { command, transport: lc.TransportKind.stdio };
  const clientOptions = {
    documentSelector: [{ scheme: "file", language: "mcaml" }],
  };
  client = new lc.LanguageClient("mcaml", "MCaml", serverOptions, clientOptions);
  client.start();
  context.subscriptions.push({ dispose: () => client && client.stop() });
}

function deactivate() {
  return client ? client.stop() : undefined;
}

module.exports = { activate, deactivate };
