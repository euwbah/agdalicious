// The infoview: a rich webview showing what the server reports
// (agda/infoview) for the cursor position in the most recently focused Agda
// editor. Keep in sync with server/src/Agdalicious/Infoview.hs.
import * as crypto from "crypto";
import * as vscode from "vscode";
import type { GoalActionReply } from "./lsp";
import type { Lsp } from "./lsp";
import { isAgda } from "./unicode";

const METHOD = "agda/infoview";

interface LspPosition {
  line: number;
  character: number;
}

interface LspRange {
  start: LspPosition;
  end: LspPosition;
}

interface LspDiagnostic {
  range: LspRange;
  severity?: number | null;
  code?: string | number | { value?: string | number } | null;
  source?: string | null;
  message: string;
}

interface ContextEntry {
  reifiedName: string;
  binding: string;
  originalName?: string | null;
  inScope: boolean;
}

interface InfoviewGoal {
  goalId: number;
  name: string;
  goalType: string;
  haveType?: string | null;
  context: string[];
  contextEntries: ContextEntry[];
  range: LspRange;
  current: boolean;
  goalKind?: string | null;
}

interface InfoviewAction {
  title: string;
  kind: string;
  detail?: string | null;
  command?: string | null;
  arguments?: unknown[] | null;
  edit?: unknown | null;
  preferred: boolean;
}

interface InfoviewResult {
  documentVersion?: number | null;
  goals: InfoviewGoal[];
  diagnostics: LspDiagnostic[];
  actions: InfoviewAction[];
  messages: string[];
}

interface ActionResultView {
  title: string;
  reply?: GoalActionReply;
  error?: string;
}

interface ViewState {
  file?: string;
  position?: { line: number; character: number };
  version?: number | null;
  goals: InfoviewGoal[];
  diagnostics: LspDiagnostic[];
  actions: InfoviewAction[];
  actionResult?: ActionResultView;
  error?: string;
}

export class Infoview implements vscode.Disposable {
  private panel: vscode.WebviewPanel | undefined;
  private timer: NodeJS.Timeout | undefined;
  // the latest request, so that an older reply does not overwrite a newer one
  private generation = 0;
  private sourceUri: vscode.Uri | undefined;
  private actions: InfoviewAction[] = [];
  private currentState: ViewState = { goals: [], diagnostics: [], actions: [] };
  private lastActionResult: ActionResultView | undefined;
  private readonly subscriptions: vscode.Disposable[] = [];

  constructor(private readonly lsp: Lsp) {
    this.subscriptions.push(
      vscode.window.onDidChangeTextEditorSelection((e) => this.schedule(e.textEditor)),
      vscode.window.onDidChangeActiveTextEditor((e) => e && this.schedule(e)),
      // typing in a hole changes the expression whose type we show
      vscode.workspace.onDidChangeTextDocument((e) => {
        const editor = this.currentSourceEditor();
        if (editor && e.document === editor.document) {
          this.schedule(editor);
        }
      }),
      // a check finished: what the server knows about the goals changed
      vscode.languages.onDidChangeDiagnostics(() => {
        const editor = this.currentSourceEditor();
        if (editor) {
          this.schedule(editor);
        }
      }),
    );
  }

  private isSource(editor: vscode.TextEditor): boolean {
    return isAgda(editor.document) && editor.document.uri.scheme === "file";
  }

  private currentSourceEditor(): vscode.TextEditor | undefined {
    const active = vscode.window.activeTextEditor;
    if (active && this.isSource(active)) {
      return active;
    }
    if (this.sourceUri !== undefined) {
      const same = vscode.window.visibleTextEditors.find(
        (e) => this.isSource(e) && e.document.uri.toString() === this.sourceUri!.toString(),
      );
      if (same) {
        return same;
      }
    }
    return vscode.window.visibleTextEditors.find((e) => this.isSource(e));
  }

  private isOpen(): boolean {
    return this.panel !== undefined;
  }

  async toggle(): Promise<void> {
    if (this.isOpen()) {
      await this.close();
    } else {
      await this.open();
    }
  }

  async open(): Promise<void> {
    const source = this.currentSourceEditor();
    if (this.panel === undefined) {
      const panel = vscode.window.createWebviewPanel(
        "agdalicious.infoview",
        "Agda Infoview",
        { viewColumn: vscode.ViewColumn.Beside, preserveFocus: true },
        { enableScripts: true, retainContextWhenHidden: true, localResourceRoots: [] },
      );
      this.panel = panel;
      panel.onDidDispose(
        () => {
          if (this.panel === panel) {
            this.panel = undefined;
          }
        },
        undefined,
        this.subscriptions,
      );
      panel.webview.onDidReceiveMessage((msg) => void this.onMessage(msg), undefined, this.subscriptions);
      panel.webview.html = this.html(panel.webview);
    } else {
      this.panel.reveal(vscode.ViewColumn.Beside, true);
    }
    if (source) {
      await this.update(source);
    } else {
      this.postState({
        goals: [],
        diagnostics: [],
        actions: [],
        error: "Open an Agda file to see its goals and context.",
      });
    }
  }

  async close(): Promise<void> {
    this.panel?.dispose();
    this.panel = undefined;
  }

  private schedule(editor: vscode.TextEditor): void {
    if (!this.isOpen() || !this.isSource(editor)) {
      return;
    }
    if (this.timer !== undefined) {
      clearTimeout(this.timer);
    }
    this.timer = setTimeout(() => {
      this.timer = undefined;
      void this.update(editor);
    }, 120);
  }

  private scheduleCurrent(): void {
    const editor = this.currentSourceEditor();
    if (editor) {
      this.schedule(editor);
    }
  }

  private async update(editor: vscode.TextEditor): Promise<void> {
    if (!this.isOpen() || !this.isSource(editor)) {
      return;
    }
    const uri = editor.document.uri;
    if (this.sourceUri === undefined || this.sourceUri.toString() !== uri.toString()) {
      this.lastActionResult = undefined;
    }
    this.sourceUri = uri;
    const generation = ++this.generation;
    const client = this.lsp.running;
    if (client === undefined) {
      this.postState({
        file: vscode.workspace.asRelativePath(uri),
        goals: [],
        diagnostics: [],
        actions: [],
        error: "agdalicious-lsp is not running.",
      });
      return;
    }
    let result: InfoviewResult | null;
    try {
      result = await client.sendRequest<InfoviewResult | null>(METHOD, {
        textDocument: { uri: client.code2ProtocolConverter.asUri(uri) },
        position: client.code2ProtocolConverter.asPosition(editor.selection.active),
      });
    } catch (err) {
      if (generation !== this.generation) {
        return;
      }
      this.postState({
        file: vscode.workspace.asRelativePath(uri),
        goals: [],
        diagnostics: [],
        actions: [],
        error: `error: ${err instanceof Error ? err.message : String(err)}`,
      });
      return;
    }
    if (generation !== this.generation || result === null) {
      return;
    }
    this.actions = result.actions ?? [];
    this.postState({
      file: vscode.workspace.asRelativePath(uri),
      position: { line: editor.selection.active.line + 1, character: editor.selection.active.character + 1 },
      version: result.documentVersion,
      goals: result.goals ?? [],
      diagnostics: result.diagnostics ?? [],
      actions: this.actions,
      actionResult: this.lastActionResult,
    });
  }

  private postState(state: ViewState): void {
    this.currentState = state;
    void this.panel?.webview.postMessage({ type: "state", state });
  }

  private async onMessage(message: unknown): Promise<void> {
    if (typeof message !== "object" || message === null) {
      return;
    }
    const msg = message as { type?: string; index?: number; range?: LspRange };
    switch (msg.type) {
      case "ready":
        this.postState(this.currentState);
        break;
      case "refresh":
        this.scheduleCurrent();
        break;
      case "reveal":
        if (this.sourceUri && msg.range) {
          await this.reveal(this.sourceUri, msg.range);
        }
        break;
      case "action":
        if (typeof msg.index === "number") {
          const action = this.actions[msg.index];
          if (action) {
            await this.runAction(action);
          }
        }
        break;
    }
  }

  private toRange(range: LspRange): vscode.Range {
    return new vscode.Range(
      range.start.line,
      range.start.character,
      range.end.line,
      range.end.character,
    );
  }

  private async reveal(uri: vscode.Uri, range: LspRange): Promise<void> {
    const doc = await vscode.workspace.openTextDocument(uri);
    const existing = vscode.window.visibleTextEditors.find(
      (e) => e.document.uri.toString() === uri.toString(),
    );
    const editor = await vscode.window.showTextDocument(doc, {
      viewColumn: existing?.viewColumn ?? vscode.ViewColumn.One,
      preserveFocus: false,
      preview: false,
    });
    const r = this.toRange(range);
    editor.selection = new vscode.Selection(r.start, r.start);
    editor.revealRange(r, vscode.TextEditorRevealType.InCenterIfOutsideViewport);
  }

  private async applyEdit(edit: unknown): Promise<boolean> {
    const we = new vscode.WorkspaceEdit();
    if (typeof edit === "object" && edit !== null) {
      const raw = edit as {
        changes?: Record<string, { range: LspRange; newText: string }[]>;
        documentChanges?: {
          textDocument?: { uri: string };
          edits?: { range: LspRange; newText: string }[];
        }[];
      };
      for (const [rawUri, edits] of Object.entries(raw.changes ?? {})) {
        const uri = vscode.Uri.parse(rawUri);
        for (const te of edits) {
          we.replace(uri, this.toRange(te.range), te.newText);
        }
      }
      for (const change of raw.documentChanges ?? []) {
        if (change.textDocument !== undefined && Array.isArray(change.edits)) {
          const uri = vscode.Uri.parse(change.textDocument.uri);
          for (const te of change.edits) {
            we.replace(uri, this.toRange(te.range), te.newText);
          }
        }
      }
    }
    return vscode.workspace.applyEdit(we);
  }

  private async runAction(action: InfoviewAction): Promise<void> {
    if (action.edit !== undefined && action.edit !== null) {
      const applied = await this.applyEdit(action.edit);
      this.lastActionResult = {
        title: action.title,
        reply: {
          changed: applied,
          notes: [
            {
              level: applied ? "info" : "error",
              text: applied ? "Applied edit." : "Could not apply edit.",
            },
          ],
        },
      };
      if (applied) {
        await new Promise((resolve) => setTimeout(resolve, 150));
      }
      this.scheduleCurrent();
      this.postState({ ...this.currentState, actionResult: this.lastActionResult });
      return;
    }
    if (action.command === "agdalicious.goal") {
      const reply = await this.lsp.runGoal(action.arguments ?? []);
      if (reply === undefined) {
        return;
      }
      this.lastActionResult = { title: action.title, reply };
      if (reply.changed) {
        await new Promise((resolve) => setTimeout(resolve, 150));
      }
      this.scheduleCurrent();
      this.postState({ ...this.currentState, actionResult: this.lastActionResult });
      return;
    }
    if (action.command !== undefined && action.command !== null) {
      const args = action.arguments ?? [];
      try {
        await vscode.commands.executeCommand(action.command, ...args);
      } catch (err) {
        this.lastActionResult = {
          title: action.title,
          error: err instanceof Error ? err.message : String(err),
        };
        this.postState({ ...this.currentState, actionResult: this.lastActionResult });
      }
    }
  }

  dispose(): void {
    if (this.timer !== undefined) {
      clearTimeout(this.timer);
    }
    this.panel?.dispose();
    for (const s of this.subscriptions) {
      s.dispose();
    }
  }

  private html(webview: vscode.Webview): string {
    const nonce = crypto.randomBytes(16).toString("base64");
    const csp = [
      "default-src 'none'",
      "style-src 'unsafe-inline'",
      `script-src 'nonce-${nonce}'`,
      `img-src ${webview.cspSource} data:`,
    ].join("; ");
    return `<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta http-equiv="Content-Security-Policy" content="${csp}">
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<style>
  :root {
    color-scheme: light dark;
    --card-bg: var(--vscode-editorWidget-background, var(--vscode-editor-background));
    --card-border: var(--vscode-widget-border, var(--vscode-panel-border, #444));
    --muted: var(--vscode-descriptionForeground, #888);
    --link: var(--vscode-textLink-foreground, #3794ff);
    --accent: var(--vscode-focusBorder, #007fd4);
    --error: var(--vscode-editorError-foreground, #f14c4c);
    --warning: var(--vscode-editorWarning-foreground, #cca700);
    --info: var(--vscode-editorInfo-foreground, #3794ff);
    --hint: var(--vscode-editorHint-foreground, #999);
    --code-bg: var(--vscode-textCodeBlock-background, rgba(127, 127, 127, 0.12));
    --font: var(--vscode-font-family, system-ui, sans-serif);
    --mono: var(--vscode-editor-font-family, "Cascadia Code", Consolas, monospace);
  }
  html {
    font-size: calc((var(--vscode-font-size, 13px) + 2pt) * var(--font-scale, 1));
  }
  * { box-sizing: border-box; }
  body {
    margin: 0;
    padding: 0;
    color: var(--vscode-editor-foreground, var(--vscode-foreground));
    background: var(--vscode-editor-background);
    font-family: var(--font);
    font-size: 1rem;
    line-height: 1.45;
  }
  header {
    position: sticky;
    top: 0;
    z-index: 2;
    display: flex;
    align-items: center;
    gap: 8px;
    padding: 9px 12px;
    background: var(--vscode-sideBar-background, var(--vscode-editor-background));
    border-bottom: 1px solid var(--card-border);
  }
  header h1 { margin: 0; font-size: 1em; font-weight: 600; letter-spacing: 0.02em; }
  header .meta { color: var(--muted); font-size: 0.8em; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; flex: 1; }
  .icon-button {
    border: 1px solid transparent;
    background: transparent;
    color: var(--vscode-icon-foreground, var(--vscode-foreground));
    border-radius: 4px;
    cursor: pointer;
    padding: 3px 6px;
    font: inherit;
  }
  .icon-button:hover { background: var(--vscode-toolbar-hoverBackground, rgba(127,127,127,0.2)); }
  main { padding: 12px; display: flex; flex-direction: column; gap: 14px; }
  section { display: flex; flex-direction: column; gap: 8px; }
  h2 {
    margin: 0;
    font-size: 0.95em;
    font-weight: 600;
    color: var(--vscode-foreground);
    display: flex;
    align-items: baseline;
    gap: 6px;
  }
  .count { font-weight: 500; opacity: 0.7; font-size: 0.9em; }
  .card {
    background: var(--card-bg);
    border: 1px solid var(--card-border);
    border-radius: 6px;
    padding: 10px 12px;
  }
  .goal.current { border-left: 3px solid var(--accent); }
  .goal-head {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 8px;
    margin-bottom: 6px;
  }
  .goal-name { font-family: var(--mono); font-size: 1em; font-weight: 600; color: var(--vscode-symbolIcon-functionForeground, var(--vscode-foreground)); }
  .result-title { font-family: var(--font); font-size: 1em; font-weight: 600; }
  .location {
    border: 0;
    background: transparent;
    color: var(--link);
    cursor: pointer;
    font: inherit;
    font-size: 0.8em;
    padding: 0;
    white-space: nowrap;
  }
  .location:hover { text-decoration: underline; }
  code, pre, .mono {
    font-family: var(--mono);
  }
  pre {
    margin: 0;
    white-space: pre-wrap;
    overflow-wrap: anywhere;
    background: var(--code-bg);
    border-radius: 4px;
    padding: 7px 9px;
    font-size: 0.9em;
    line-height: 1.4;
  }
  .goal-compare {
    display: grid;
    grid-template-columns: max-content max-content;
    gap: 4px 10px;
    align-items: baseline;
    margin: 4px 0 8px;
  }
  .goal-compare-label { color: var(--muted); font-size: 0.85em; }
  .goal-compare code { font-size: 0.95em; }
  .goal-compare .match { color: var(--vscode-testing-iconPassed, #73c991); }
  .goal-compare .mismatch { color: var(--warning); }
  .context { width: auto; border-collapse: collapse; font-family: var(--mono); font-size: 0.9em; margin-top: 2px; }
  .context td { padding: 3px 4px; vertical-align: top; border-top: 1px solid var(--card-border); }
  .context tr:first-child td { border-top: 0; }
  .context .hyp-name { color: var(--vscode-debugTokenExpression-name, #9cdcfe); white-space: nowrap; text-align: right; padding-right: 0; }
  .context .hyp-name::after { content: " :"; color: var(--muted); }
  .context .hyp-type { color: var(--vscode-foreground); overflow-wrap: anywhere; padding-left: 7px; }
  .context .hyp-meta { color: var(--muted); font-family: var(--font); font-size: 0.8em; margin-left: 5px; }
  .goals-list { display: flex; flex-direction: column; gap: 4px; }
  .goal-row {
    display: flex;
    align-items: baseline;
    justify-content: space-between;
    gap: 8px;
    width: 100%;
    text-align: left;
    border: 1px solid transparent;
    border-radius: 4px;
    background: transparent;
    color: var(--vscode-foreground);
    cursor: pointer;
    font: inherit;
    padding: 4px 6px;
    font-family: var(--mono);
    font-size: 0.9em;
  }
  .goal-row:hover { background: var(--vscode-list-hoverBackground, rgba(127,127,127,0.15)); }
  .goal-row.current { background: var(--vscode-list-activeSelectionBackground, rgba(0,127,212,0.16)); color: var(--vscode-list-activeSelectionForeground, var(--vscode-foreground)); }
  .goal-row .goal-row-type { color: var(--muted); overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
  .actions-group { display: flex; flex-direction: column; gap: 5px; }
  .actions-label { color: var(--muted); font-size: 0.85em; margin-top: 2px; }
  .action-buttons { display: flex; flex-wrap: wrap; gap: 5px; }
  .action {
    border: 1px solid var(--vscode-button-border, transparent);
    background: var(--vscode-button-secondaryBackground, rgba(127,127,127,0.18));
    color: var(--vscode-button-secondaryForeground, var(--vscode-foreground));
    border-radius: 4px;
    padding: 4px 8px;
    cursor: pointer;
    font: inherit;
    font-size: 0.92em;
    text-align: left;
  }
  .action:hover { background: var(--vscode-button-secondaryHoverBackground, rgba(127,127,127,0.3)); }
  .action.edit {
    background: var(--vscode-button-background, #0e639c);
    color: var(--vscode-button-foreground, #fff);
  }
  .action.edit:hover { background: var(--vscode-button-hoverBackground, #1177bb); }
  .action.quickfix { border-color: var(--vscode-editorLightBulb-foreground, var(--accent)); }
  .action.preferred { font-weight: 600; }
  .diagnostic { border-left: 3px solid var(--hint); padding: 8px 10px; }
  .diagnostic.sev-1 { border-left-color: var(--error); }
  .diagnostic.sev-2 { border-left-color: var(--warning); }
  .diagnostic.sev-3 { border-left-color: var(--info); }
  .diagnostic.sev-4 { border-left-color: var(--hint); }
  .diag-head { display: flex; align-items: baseline; gap: 7px; margin-bottom: 4px; flex-wrap: wrap; }
  .badge { font-size: 0.78em; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em; }
  .diag-1 .badge { color: var(--error); }
  .diag-2 .badge { color: var(--warning); }
  .diag-3 .badge { color: var(--info); }
  .diag-4 .badge { color: var(--hint); }
  .diag-source { color: var(--muted); font-size: 0.85em; }
  .diag-message { white-space: pre-wrap; overflow-wrap: anywhere; font-size: 0.92em; }
  details summary { cursor: pointer; color: var(--link); font-size: 0.92em; padding: 2px 0; }
  details > .card, details > .goals-list { margin-top: 6px; }
  .note { border-left: 3px solid var(--info); padding: 5px 8px; margin-top: 5px; background: var(--code-bg); border-radius: 0 4px 4px 0; white-space: pre-wrap; overflow-wrap: anywhere; font-family: var(--mono); font-size: 0.92em; }
  .note.error { border-left-color: var(--error); }
  .note.warning { border-left-color: var(--warning); }
  .note.info { border-left-color: var(--info); }
  .empty { color: var(--muted); font-size: 0.92em; padding: 4px 0; }
  .error-box { border-left: 3px solid var(--error); color: var(--error); }
  .updated { color: var(--muted); font-size: 0.85em; }
</style>
</head>
<body>
<header>
  <h1>Agda Infoview</h1>
  <span class="meta" id="meta"></span>
  <button class="icon-button" id="refresh" title="Refresh">↻</button>
</header>
<main id="app"></main>
<script nonce="${nonce}">
(function () {
  const vscode = acquireVsCodeApi();
  const app = document.getElementById("app");
  const meta = document.getElementById("meta");
  let state = { goals: [], diagnostics: [], actions: [] };

  function el(tag, className, text) {
    const node = document.createElement(tag);
    if (className) node.className = className;
    if (text !== undefined && text !== null) node.textContent = text;
    return node;
  }

  function reveal(range) {
    vscode.postMessage({ type: "reveal", range: range });
  }

  function locationButton(range) {
    const button = el("button", "location", "line " + (range.start.line + 1) + ", col " + (range.start.character + 1));
    button.title = "Go to location";
    button.addEventListener("click", function () { reveal(range); });
    return button;
  }

  function section(title, count) {
    const sec = el("section");
    const h = el("h2");
    h.appendChild(document.createTextNode(title));
    if (count !== undefined) h.appendChild(el("span", "count", String(count)));
    sec.appendChild(h);
    return sec;
  }

  function renderGoals() {
    const goals = state.goals || [];
    const current = goals.find(function (g) { return g.current; });
    const sec = section("Goals", goals.length);
    if (goals.length === 0) {
      sec.appendChild(el("div", "empty", "No visible goals. Move the cursor into a hole."));
      app.appendChild(sec);
      return;
    }
    if (current) {
      const card = el("div", "card goal current");
      const head = el("div", "goal-head");
      head.appendChild(el("span", "goal-name", current.name));
      head.appendChild(locationButton(current.range));
      card.appendChild(head);
      const compare = el("div", "goal-compare");
      compare.appendChild(el("span", "goal-compare-label", "Goal"));
      compare.appendChild(el("code", "", current.goalType || "?"));
      if (current.haveType !== undefined && current.haveType !== null) {
        compare.appendChild(el("span", "goal-compare-label", "Have"));
        const has = current.haveType;
        const cls = has === current.goalType ? "match" : "mismatch";
        compare.appendChild(el("code", cls, has));
      }
      card.appendChild(compare);
      const entries = current.contextEntries || [];
      if (entries.length > 0) {
        const table = el("table", "context");
        entries.forEach(function (entry) {
          const row = document.createElement("tr");
          const name = el("td", "hyp-name", entry.reifiedName);
          if (entry.originalName && entry.originalName !== entry.reifiedName) {
            name.appendChild(el("span", "hyp-meta", "(" + entry.originalName + ")"));
          }
          if (!entry.inScope) name.appendChild(el("span", "hyp-meta", "not in scope"));
          row.appendChild(name);
          row.appendChild(el("td", "hyp-type", entry.binding));
          table.appendChild(row);
        });
        card.appendChild(table);
      } else if (current.context && current.context.length > 0) {
        const pre = el("pre");
        pre.textContent = current.context.join("\\n");
        card.appendChild(pre);
      } else {
        card.appendChild(el("div", "empty", "No hypotheses in scope."));
      }
      sec.appendChild(card);
    }
    const others = goals.filter(function (g) { return !g.current; });
    if (others.length > 0) {
      const details = el("details");
      details.appendChild(el("summary", "", "Other goals (" + others.length + ")"));
      const list = el("div", "goals-list");
      others.forEach(function (g) {
        const row = el("button", "goal-row");
        row.title = "Go to " + g.name;
        row.appendChild(el("span", "", g.name + " : " + (g.goalType || "?")));
        row.appendChild(el("span", "goal-row-type", "line " + (g.range.start.line + 1)));
        row.addEventListener("click", function () { reveal(g.range); });
        list.appendChild(row);
      });
      details.appendChild(list);
      sec.appendChild(details);
    }
    app.appendChild(sec);
  }

  function renderActions() {
    const actions = state.actions || [];
    const sec = section("Actions");
    if (actions.length === 0) {
      sec.appendChild(el("div", "empty", "No actions available here."));
      app.appendChild(sec);
      return;
    }
    const groups = [
      { kind: "edit", label: "Edit goal" },
      { kind: "query", label: "Inspect / query" },
      { kind: "quickfix", label: "Quick fixes & suggestions" }
    ];
    let rendered = 0;
    groups.forEach(function (group) {
      const items = actions.map(function (action, index) { return { action: action, index: index }; })
        .filter(function (item) { return item.action.kind === group.kind; });
      if (items.length === 0) return;
      rendered += items.length;
      const wrap = el("div", "actions-group");
      wrap.appendChild(el("div", "actions-label", group.label));
      const buttons = el("div", "action-buttons");
      items.forEach(function (item) {
        const action = item.action;
        const button = el("button", "action " + action.kind + (action.preferred ? " preferred" : ""));
        button.appendChild(document.createTextNode(action.title));
        if (action.detail) {
          button.title = action.kind === "quickfix" ? action.detail : "Prompt: " + action.detail;
        }
        button.addEventListener("click", function () {
          vscode.postMessage({ type: "action", index: item.index });
        });
        buttons.appendChild(button);
      });
      wrap.appendChild(buttons);
      sec.appendChild(wrap);
    });
    const other = actions.map(function (action, index) { return { action: action, index: index }; })
      .filter(function (item) { return ["edit", "query", "quickfix"].indexOf(item.action.kind) < 0; });
    if (other.length > 0) {
      rendered += other.length;
      const wrap = el("div", "actions-group");
      wrap.appendChild(el("div", "actions-label", "More actions"));
      const buttons = el("div", "action-buttons");
      other.forEach(function (item) {
        const button = el("button", "action", item.action.title);
        button.addEventListener("click", function () {
          vscode.postMessage({ type: "action", index: item.index });
        });
        buttons.appendChild(button);
      });
      wrap.appendChild(buttons);
      sec.appendChild(wrap);
    }
    if (rendered === 0) sec.appendChild(el("div", "empty", "No actions available here."));
    app.appendChild(sec);
  }

  function renderResult() {
    const result = state.actionResult;
    if (!result) return;
    const sec = section("Last action");
    const card = el("div", "card");
    const head = el("div", "goal-head");
    head.appendChild(el("span", "result-title", result.title));
    if (result.reply && result.reply.changed) head.appendChild(el("span", "updated", "document updated"));
    card.appendChild(head);
    if (result.error) {
      card.appendChild(el("div", "note error", result.error));
    } else if (result.reply) {
      const notes = result.reply.notes || [];
      if (notes.length === 0) card.appendChild(el("div", "empty", "Done."));
      notes.forEach(function (note) {
        const level = note.level === "error" || note.level === "warning" ? note.level : "info";
        card.appendChild(el("div", "note " + level, note.text));
      });
    }
    sec.appendChild(card);
    app.appendChild(sec);
  }

  function severityInfo(severity) {
    switch (severity) {
      case 1: return { label: "Error", cls: "1" };
      case 2: return { label: "Warning", cls: "2" };
      case 3: return { label: "Info", cls: "3" };
      case 4: return { label: "Hint", cls: "4" };
      default: return { label: "Message", cls: "4" };
    }
  }

  function codeText(code) {
    if (code === undefined || code === null) return "";
    if (typeof code === "object") {
      if (code.value !== undefined) return String(code.value);
      return "";
    }
    return String(code);
  }

  function renderDiagnostics() {
    const diagnostics = state.diagnostics || [];
    const sec = section("Diagnostics", diagnostics.length);
    if (diagnostics.length === 0) {
      sec.appendChild(el("div", "empty", "No diagnostics."));
      app.appendChild(sec);
      return;
    }
    diagnostics.forEach(function (d) {
      const info = severityInfo(d.severity);
      const card = el("div", "card diagnostic sev-" + info.cls + " diag-" + info.cls);
      const head = el("div", "diag-head");
      head.appendChild(el("span", "badge", info.label));
      if (d.source) head.appendChild(el("span", "diag-source", d.source + (codeText(d.code) ? " · " + codeText(d.code) : "")));
      head.appendChild(locationButton(d.range));
      card.appendChild(head);
      card.appendChild(el("div", "diag-message", d.message));
      sec.appendChild(card);
    });
    app.appendChild(sec);
  }

  function render() {
    app.textContent = "";
    if (state.file) {
      meta.textContent = state.file + (state.position ? " : " + state.position.line + ":" + state.position.character : "") + (state.version !== undefined && state.version !== null ? " · v" + state.version : "");
    } else {
      meta.textContent = "";
    }
    if (state.error) {
      const sec = section("Infoview");
      const box = el("div", "card error-box", state.error);
      sec.appendChild(box);
      app.appendChild(sec);
      return;
    }
    renderGoals();
    renderActions();
    renderResult();
    renderDiagnostics();
  }

  document.getElementById("refresh").addEventListener("click", function () {
    vscode.postMessage({ type: "refresh" });
  });
  window.addEventListener("message", function (event) {
    const msg = event.data;
    if (msg && msg.type === "state") {
      state = msg.state || { goals: [], diagnostics: [], actions: [] };
      render();
    }
  });

  let fontScale = 1;
  try {
    const saved = vscode.getState();
    if (saved && typeof saved.fontScale === "number" && isFinite(saved.fontScale)) {
      fontScale = Math.min(2.5, Math.max(0.7, saved.fontScale));
    }
  } catch (e) {}
  function applyFontScale() {
    document.documentElement.style.setProperty("--font-scale", String(fontScale));
    try { vscode.setState({ fontScale: fontScale }); } catch (e) {}
  }
  applyFontScale();
  window.addEventListener("wheel", function (event) {
    if (!event.ctrlKey) return;
    event.preventDefault();
    fontScale = Math.min(2.5, Math.max(0.7, fontScale + (event.deltaY < 0 ? 0.1 : -0.1)));
    applyFontScale();
  }, { passive: false });
  window.addEventListener("keydown", function (event) {
    if (!(event.ctrlKey || event.metaKey)) return;
    if (event.key === "=" || event.key === "+") {
      event.preventDefault();
      fontScale = Math.min(2.5, fontScale + 0.1);
      applyFontScale();
    } else if (event.key === "-" || event.key === "_") {
      event.preventDefault();
      fontScale = Math.max(0.7, fontScale - 0.1);
      applyFontScale();
    } else if (event.key === "0") {
      event.preventDefault();
      fontScale = 1;
      applyFontScale();
    }
  });

  vscode.postMessage({ type: "ready" });
})();
</script>
</body>
</html>`;
  }
}
