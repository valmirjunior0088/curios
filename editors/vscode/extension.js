// What the extension does beyond its grammar: launch `curios wonder --server` for Curios documents and let the language client paint what it publishes. The server is the `curios` binary itself, so there is nothing to download and no version to pin — the compiler the user runs is the one whose diagnostics they see.
//
// Two things it will not do. It will not start the server in an untrusted workspace: the server elaborates the workspace's own sources, which is running the workspace's code, and that is what the `limited` trust declaration in the manifest promises. It will not guess at a binary either — when the compiler is missing it says so, with a button that copies the one-line installer.
const vscode = require("vscode");
const { LanguageClient } = require("vscode-languageclient/node");

const INSTALL_COMMAND =
  "curl -fsSL https://github.com/valmirjunior0088/curios/releases/latest/download/install.sh | sh";

// The client of the server that is meant to be up, beside the promise of its start.
let server;

const serverPath = () =>
  vscode.workspace.getConfiguration("curios").get("serverPath") || "curios";

// The rejection carries the spawn failure, which names the path that was tried; the installer is offered beside it because a missing compiler is the overwhelmingly likely cause and is one paste to fix.
const report = async (error) => {
  const copy = "Copy install command";
  const choice = await vscode.window.showErrorMessage(
    `Could not start the Curios language server (${serverPath()}): ${error.message ?? error}`,
    copy,
  );

  if (choice === copy) {
    await vscode.env.clipboard.writeText(INSTALL_COMMAND);
  }
};

// Nothing waits for the server to come up. `report` resolves only when the user dismisses its notification, so awaiting this would leave activation — or a command — pending for as long as the notification sits there unread.
const start = () => {
  const client = new LanguageClient(
    "curios",
    "Curios",
    { command: serverPath(), args: ["wonder", "--server"] },
    { documentSelector: [{ scheme: "file", language: "curios" }] },
  );

  const starting = { client, started: client.start() };
  server = starting;

  // A start that fails once a restart has replaced it is not reported: the path the report names is the newer server's.
  starting.started.catch((error) => {
    if (server === starting) {
      server = undefined;
      report(error).catch(() => {});
    }
  });
};

// A client refuses to stop while it starts, so its start is waited for. One that failed leaves nothing to stop, and a server that does not stop in time is ended by its client, which says so in its output.
const stop = async () => {
  const stopping = server;
  server = undefined;
  await stopping?.started.then(() => stopping.client.dispose()).catch(() => {});
};

// Trust is checked here because the command and a changed setting both reach it in a workspace nobody has trusted yet. Activation makes the check itself and says nothing, and a grant of trust needs none.
//
// The old server is not waited for: a second restart arriving during that wait would find nothing to stop, and of the two servers then started one would be held by nothing.
const restart = () => {
  stop();

  if (!vscode.workspace.isTrusted) {
    vscode.window.showInformationMessage(
      "The Curios language server stays off until this workspace is trusted.",
    );
    return;
  }

  start();
};

exports.activate = (context) => {
  context.subscriptions.push(
    vscode.commands.registerCommand("curios.restartServer", restart),
    // A setting that names a different binary is only observed on a restart, so restarting is what the change does. Restarting rather than reconfiguring a live client also covers the case this exists for: the server failed to start, and pointing the setting at a working binary is the fix.
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (event.affectsConfiguration("curios.serverPath")) {
        restart();
      }
    }),
    // Never fires in a workspace that was trusted to begin with, and starts the server without a reload in one that becomes trusted.
    vscode.workspace.onDidGrantWorkspaceTrust(() => start()),
    { dispose: stop },
  );

  if (vscode.workspace.isTrusted) {
    start();
  }
};

exports.deactivate = stop;
