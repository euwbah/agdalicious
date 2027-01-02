// Starts agdalicious-lsp for the Agda files of the workspace and does the
// editor's part of the server's commands (see the server's Server.hs and
// nvim/lua/agdalicious/lsp.lua):
//   * agdalicious.goal: a code action in a hole. If the command works on what
//     is in the hole and the hole is empty, ask for it first.
//   * agdalicious.compute: evaluate an expression in the scope of a document
//     (asked for if not given), and show what it came to.
import * as cp from "child_process";
import * as fs from "fs";
import * as path from "path";
import * as vscode from "vscode";
import { LanguageClient, LanguageClientOptions, ServerOptions } from "vscode-languageclient/node";

const GOAL = "agdalicious.goal";
const COMPUTE = "agdalicious.compute";
const README = "https://github.com/quoteme/agdalicious#readme";

/** Where `name` is on PATH (as the server will look for it), if it is. */
function onPath(name: string): string | undefined {
  const exts = process.platform === "win32" ? (process.env.PATHEXT ?? ".EXE;.CMD;.BAT").split(";") : [""];
  for (const dir of (process.env.PATH ?? "").split(path.delimiter)) {
    for (const ext of exts) {
      const file = path.join(dir, name + ext);
      try {
        fs.accessSync(file, fs.constants.X_OK);
        if (fs.statSync(file).isFile()) {
          return file;
        }
      } catch {
        // not here
      }
    }
  }
  return undefined;
}

interface ComputeReply {
  expression: string;
  result?: string;
  error?: string;
}

export interface ActionResultNote {
  level: "error" | "warning" | "info" | string;
  text: string;
}

export interface GoalActionReply {
  changed: boolean;
  notes: ActionResultNote[];
}

export class Lsp implements vscode.Disposable {
  private client: LanguageClient | undefined;
  private process: cp.ChildProcess | undefined;
  private readonly output = vscode.window.createOutputChannel("agdalicious");
  private readonly subscriptions: vscode.Disposable[] = [this.output];

  // extensionPath: where the platform-specific package keeps its binary
  constructor(private readonly extensionPath: string) {
    this.subscriptions.push(
      vscode.workspace.onDidChangeConfiguration((e) => {
        // the server only reads these when it starts
        if (
          e.affectsConfiguration("agdalicious.lsp") ||
          e.affectsConfiguration("agdalicious.foreign") ||
          e.affectsConfiguration("agdalicious.debounce")
        ) {
          void this.restart();
        }
      }),
    );
  }

  get running(): LanguageClient | undefined {
    return this.client?.isRunning() ? this.client : undefined;
  }

  async start(): Promise<void> {
    const config = vscode.workspace.getConfiguration("agdalicious");
    // the server runs agda from PATH, and does not get far without it
    if (onPath("agda") === undefined) {
      void this.agdaNotFound();
      return;
    }
    const [command, ...args] = this.serverCommand(config);
    this.output.appendLine(`starting ${[command, ...args].join(" ")}`);
    const serverOptions: ServerOptions = () => {
      const child = cp.spawn(command, args, { stdio: ["pipe", "pipe", "pipe"] });
      this.process = child;
      child.once("exit", () => {
        if (this.process === child) {
          this.process = undefined;
        }
      });
      return new Promise((resolve, reject) => {
        child.once("error", reject);
        child.once("spawn", () => {
          child.removeListener("error", reject);
          child.on("error", (err) => this.output.appendLine(`server process error: ${String(err)}`));
          resolve({ process: child, detached: false });
        });
      });
    };
    const clientOptions: LanguageClientOptions = {
      documentSelector: [{ scheme: "file", language: "agda" }],
      initializationOptions: {
        agdalicious: {
          foreign: config.get("foreign", {}),
          debounce: config.get("debounce", 300),
        },
      },
      outputChannel: this.output,
      middleware: {
        executeCommand: (cmd, cmdArgs, next) => {
          if (cmd === GOAL) {
            return this.goal(cmdArgs, (a) => next(cmd, a), false);
          }
          if (cmd === COMPUTE) {
            return this.compute(cmdArgs, (a) => next(cmd, a));
          }
          return next(cmd, cmdArgs);
        },
      },
    };
    this.client = new LanguageClient("agdalicious", "agdalicious-lsp", serverOptions, clientOptions);
    try {
      await this.client.start();
    } catch (err) {
      const message = err instanceof Error ? err.message : String(err);
      if (/ENOENT/.test(message)) {
        void this.notFound(command);
      } else {
        void vscode.window.showErrorMessage(`agdalicious: could not start ${command} (${message}).`);
      }
    }
  }

  /**
   * The server to start: agdalicious.lsp.command if set, else the binary
   * this extension comes with (in its platform-specific packages), else
   * agdalicious-lsp from PATH.
   */
  private serverCommand(config: vscode.WorkspaceConfiguration): string[] {
    const configured = config.get<string[]>("lsp.command", []);
    if (configured.length > 0) {
      return configured;
    }
    const bundled = path.join(this.extensionPath, "server", process.platform === "win32" ? "agdalicious-lsp.exe" : "agdalicious-lsp");
    if (fs.existsSync(bundled)) {
      if (process.platform !== "win32") {
        try {
          // in case unpacking the extension lost the executable bit
          fs.accessSync(bundled, fs.constants.X_OK);
        } catch {
          fs.chmodSync(bundled, 0o755);
        }
      }
      return [bundled];
    }
    return ["agdalicious-lsp"];
  }

  private async agdaNotFound(): Promise<void> {
    const readme = "Open README";
    const message =
      "agdalicious: could not find agda on PATH. Install Agda (see the README of github.com/quoteme/agdalicious), " +
      "then run Agda: Restart.";
    this.output.appendLine(`${message} (${README})`);
    if ((await vscode.window.showErrorMessage(message, readme)) === readme) {
      await vscode.env.openExternal(vscode.Uri.parse(README));
    }
  }

  // the server is not installed (or not where agdalicious.lsp.command says)
  private async notFound(command: string): Promise<void> {
    const readme = "Open README";
    const settings = "Open Settings";
    const message =
      `agdalicious: could not find ${command}. See the README of github.com/quoteme/agdalicious ` +
      "for how to install it, or set agdalicious.lsp.command to where it is.";
    this.output.appendLine(`${message} (${README})`);
    const choice = await vscode.window.showErrorMessage(
      message,
      readme,
      settings,
    );
    if (choice === readme) {
      await vscode.env.openExternal(vscode.Uri.parse(README));
    } else if (choice === settings) {
      await vscode.commands.executeCommand("workbench.action.openSettings", "agdalicious.lsp.command");
    }
  }

  /**
   * Stop the language server and wait for its process to exit, so its
   * executable is not locked (notably on Windows) before a rebuild.
   * Returns whether there was a server to stop.
   */
  async stop(): Promise<boolean> {
    const old = this.client;
    const child = this.process;
    this.client = undefined;
    const wasRunning = old !== undefined || child !== undefined;
    if (old !== undefined) {
      try {
        await old.dispose(2000);
      } catch {
        // it did not stop in time: kill the process below
      }
    }
    if (child !== undefined && child.exitCode === null && child.signalCode === null) {
      await new Promise<void>((resolve) => {
        let timer: NodeJS.Timeout | undefined;
        const finish = () => {
          if (timer !== undefined) {
            clearTimeout(timer);
            timer = undefined;
          }
          resolve();
        };
        child.once("exit", finish);
        try {
          child.kill();
        } catch {
          finish();
          return;
        }
        timer = setTimeout(finish, 2000);
      });
      if (child.exitCode === null && child.signalCode === null) {
        try {
          child.kill("SIGKILL");
        } catch {
          // already gone
        }
      }
    }
    if (this.process === child) {
      this.process = undefined;
    }
    return wasRunning;
  }

  async restart(): Promise<void> {
    await this.stop();
    await this.start();
    if (this.running) {
      void vscode.window.showInformationMessage("agdalicious: restarted the server");
    }
  }

  /**
   * Evaluate `expr` (asked for if undefined) in the scope of `document`, in
   * Agda's ComputeMode `mode`.
   */
  async evaluate(document: vscode.TextDocument, mode: string, expr: string | undefined): Promise<void> {
    const client = this.running;
    if (client === undefined) {
      void vscode.window.showWarningMessage("agdalicious: the language server is not running");
      return;
    }
    const uri = client.code2ProtocolConverter.asUri(document.uri);
    // goes through the middleware, as a code action's command does
    await vscode.commands.executeCommand(COMPUTE, uri, mode, expr ?? "");
  }

  dispose(): void {
    void this.stop();
    for (const s of this.subscriptions) {
      s.dispose();
    }
  }

  // arguments: document, goal, Agda's command, what to ask for if the hole
  // is empty (null if nothing), what is in the hole
  private async goal(args: unknown[], run: (args: unknown[]) => unknown, quiet: boolean): Promise<unknown> {
    const [uri, goal, command, prompt, inside] = args;
    let runArgs = args;
    if (typeof prompt === "string" && (inside === undefined || inside === null || inside === "")) {
      const input = await vscode.window.showInputBox({ title: String(command), prompt });
      if (input === undefined) {
        return undefined;
      }
      runArgs = [uri, goal, command, prompt, input];
    }
    const reply = (await run(runArgs)) as GoalActionReply | null | undefined;
    if (!quiet) {
      this.showNotes(reply);
    }
    return reply;
  }

  private showNotes(reply: GoalActionReply | null | undefined): void {
    for (const note of reply?.notes ?? []) {
      const message = `Agda: ${note.text}`;
      if (note.level === "error") {
        void vscode.window.showErrorMessage(message);
      } else if (note.level === "warning") {
        void vscode.window.showWarningMessage(message);
      } else {
        void vscode.window.showInformationMessage(message);
      }
    }
  }

  /**
   * Run a goal command for the infoview, asking for input if needed and
   * returning its notes instead of showing them as notifications.
   */
  async runGoal(args: unknown[]): Promise<GoalActionReply | undefined> {
    const client = this.running;
    if (client === undefined) {
      void vscode.window.showWarningMessage("agdalicious: the language server is not running");
      return undefined;
    }
    return this.goal(
      args,
      (a) => client.sendRequest("workspace/executeCommand", { command: GOAL, arguments: a }),
      true,
    ) as Promise<GoalActionReply | undefined>;
  }

  // arguments: document, ComputeMode, expression ("" to ask for it)
  private async compute(args: unknown[], run: (args: unknown[]) => unknown): Promise<unknown> {
    const [uri, mode, given] = args;
    let expr = typeof given === "string" ? given : "";
    if (expr === "") {
      const input = await vscode.window.showInputBox({ title: "Agda: Evaluate", prompt: `Expression (${String(mode)})` });
      if (input === undefined || input === "") {
        return undefined;
      }
      expr = input;
    }
    const reply = (await run([uri, mode, expr])) as ComputeReply | null | undefined;
    if (reply && typeof reply === "object") {
      this.show(reply);
    }
    return reply;
  }

  private show(reply: ComputeReply): void {
    const failed = reply.error !== undefined;
    const body = (failed ? reply.error : reply.result) ?? "";
    this.output.appendLine(`${reply.expression} ⟶ ${body}`);
    const message = `${reply.expression} ⟶ ${body}`;
    const open = "Show output";
    const shown = failed
      ? vscode.window.showErrorMessage(`Agda: ${message}`, open)
      : vscode.window.showInformationMessage(message, open);
    void shown.then((choice) => {
      if (choice === open) {
        this.output.show(true);
      }
    });
  }
}
