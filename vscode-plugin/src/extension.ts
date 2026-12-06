import * as vscode from "vscode";
import { ChildProcess, spawn } from "node:child_process";
import { once } from "node:events";
import { PassThrough } from "node:stream";
import * as fs from "fs";
import * as os from "os";
import * as path from "path";
import {
  CloseAction,
  LanguageClient,
  LanguageClientOptions,
  State,
  StreamInfo,
} from "vscode-languageclient/node";

let typeDecoration: vscode.TextEditorDecorationType | undefined;
let refreshTimer: NodeJS.Timeout | undefined;
let stopLanguageServer: (() => Promise<void>) | undefined;

const kipKeywordList = [
  "Bir",
  "bir",
  "ya",
  "da",
  "olabilir",
  "var",
  "olamaz",
  "değilse",
  "yazdır",
  "olsun",
  "olarak",
  "dersek",
  "için",
  "yerleşik",
];

const kipKeywordSet = new Set(kipKeywordList);
const kipTokenPattern = /\d+(?:'?\p{L}+)?|\p{L}+(?:'\p{L}+)?(?:-\p{L}+)*|[(),.]/gu;

type KipTokenKind = "word" | "number" | "paren" | "comma" | "period";

type KipToken = {
  token: string;
  kind: KipTokenKind;
  start: number;
  end: number;
};

function detectCommonKipLspPath(): string | undefined {
  const home = os.homedir();
  const candidates = [
    path.join(home, ".cargo", "bin", "kip-lsp"),
    path.join(home, ".local", "bin", "kip-lsp"),
  ];
  for (const candidate of candidates) {
    try {
      fs.accessSync(candidate, fs.constants.X_OK);
      return candidate;
    } catch {
      // Try next candidate.
    }
  }
  return undefined;
}

function getGlobalKipSetting<T>(key: string, fallback: T): T {
  const cfg = vscode.workspace.getConfiguration("kip");
  const inspected = cfg.inspect<T>(key);
  return inspected?.globalValue ?? fallback;
}

function resolveServerPath(): string {
  const configured = getGlobalKipSetting("languageServerPath", "kip-lsp").trim();
  if (configured !== "" && configured !== "kip-lsp") {
    return configured;
  }
  return detectCommonKipLspPath() ?? "kip-lsp";
}

function resolveServerArgs(): string[] {
  return getGlobalKipSetting<string[]>("languageServerArgs", []);
}

function typeHighlightEnabled(): boolean {
  const cfg = vscode.workspace.getConfiguration("kip");
  return cfg.get<boolean>("proceduralTypeHighlight.enabled") ?? true;
}

function maxProceduralChars(): number {
  const cfg = vscode.workspace.getConfiguration("kip");
  return cfg.get<number>("proceduralTypeHighlight.maxDocumentChars") ?? 200000;
}

function ensureTypeDecoration(): vscode.TextEditorDecorationType {
  if (typeDecoration) {
    return typeDecoration;
  }
  typeDecoration = vscode.window.createTextEditorDecorationType({
    color: new vscode.ThemeColor("symbolIcon.classForeground"),
  });
  return typeDecoration;
}

function tokenizeNonString(text: string): KipToken[] {
  const tokens: KipToken[] = [];
  kipTokenPattern.lastIndex = 0;
  let match: RegExpExecArray | null;
  while ((match = kipTokenPattern.exec(text)) !== null) {
    const token = match[0];
    const kind: KipTokenKind =
      token === "(" || token === ")"
        ? "paren"
        : token === ","
          ? "comma"
          : token === "."
            ? "period"
            : /^\d/.test(token)
              ? "number"
              : "word";
    tokens.push({
      token,
      kind,
      start: match.index,
      end: match.index + token.length,
    });
  }
  return tokens;
}

function typeWordIndices(tokens: KipToken[]): Set<number> {
  const indices = new Set<number>();

  let typeStart = -1;
  for (let i = 0; i < tokens.length; i += 1) {
    const token = tokens[i];
    if (token.kind !== "word") {
      continue;
    }
    if (token.token === "Bir" && typeStart === -1) {
      typeStart = i + 1;
    } else if (typeStart !== -1 && (token.token === "ya" || token.token === "olsun")) {
      for (let j = typeStart; j < i; j += 1) {
        if (tokens[j].kind === "word") {
          indices.add(j);
        }
      }
      typeStart = -1;
    }
  }

  for (let i = 0; i < tokens.length - 1; i += 1) {
    if (
      tokens[i].kind === "word" &&
      tokens[i].token === "ya" &&
      tokens[i + 1].kind === "word" &&
      tokens[i + 1].token === "bir"
    ) {
      for (let j = i + 2; j < tokens.length; j += 1) {
        if (tokens[j].kind === "word" && tokens[j].token === "ya") {
          for (let k = i + 2; k < j; k += 1) {
            if (tokens[k].kind === "word") {
              indices.add(k);
            }
          }
          break;
        }
      }
    }
  }

  for (let i = 0; i < tokens.length; i += 1) {
    if (tokens[i].kind !== "word" || tokens[i].token !== "ya") {
      continue;
    }
    let start = i + 1;
    if (
      start < tokens.length &&
      tokens[start].kind === "word" &&
      tokens[start].token === "da"
    ) {
      start += 1;
    }
    let endIndex = -1;
    for (let j = start; j < tokens.length; j += 1) {
      if (tokens[j].kind !== "word") {
        continue;
      }
      if (tokens[j].token === "ya" || tokens[j].token === "olabilir") {
        endIndex = j;
        break;
      }
    }
    if (endIndex === -1 || start >= endIndex) {
      continue;
    }
    const wordIndices: number[] = [];
    for (let j = start; j < endIndex; j += 1) {
      if (tokens[j].kind === "word") {
        wordIndices.push(j);
      }
    }
    if (wordIndices.length < 2) {
      continue;
    }
    const lastWordIndex = wordIndices[wordIndices.length - 1];
    for (const idx of wordIndices) {
      if (idx !== lastWordIndex) {
        indices.add(idx);
      }
    }
  }

  let firstUnmarkedWord = 0;
  for (let i = 0; i < tokens.length; i += 1) {
    if (tokens[i].kind !== "word") {
      firstUnmarkedWord = i + 1;
    } else if (tokens[i].token === "olarak") {
      for (let j = firstUnmarkedWord; j < i; j += 1) {
        indices.add(j);
      }
      firstUnmarkedWord = i;
    }
  }

  let defStart = 0;
  for (let i = 0; i <= tokens.length; i += 1) {
    if (i < tokens.length && tokens[i].kind !== "period") {
      continue;
    }
    let commaIndex = -1;
    for (let j = defStart; j < i; j += 1) {
      if (tokens[j].kind === "comma") {
        commaIndex = j;
        break;
      }
    }
    const parenStack: Array<{
      eligible: boolean;
      wordIndices: number[];
      hasNumber: boolean;
      hasEligibleChild: boolean;
    }> = [];
    let seenTopLevelToken = false;
    for (let j = defStart; j < i; j += 1) {
      const token = tokens[j];
      if (token.kind === "paren") {
        if (token.token === "(") {
          const eligible = commaIndex !== -1 && j < commaIndex && !seenTopLevelToken;
          parenStack.push({
            eligible,
            wordIndices: [],
            hasNumber: false,
            hasEligibleChild: false,
          });
        } else if (parenStack.length) {
          const top = parenStack.pop();
          if (!top) {
            continue;
          }
          const parent = parenStack.length ? parenStack[parenStack.length - 1] : null;
          if (parent && top.eligible) {
            parent.hasEligibleChild = true;
          }
          if (top.eligible && !top.hasNumber && top.wordIndices.length > 1) {
            for (let k = 1; k < top.wordIndices.length; k += 1) {
              indices.add(top.wordIndices[k]);
            }
          } else if (top.eligible && !top.hasNumber && top.wordIndices.length === 1 && top.hasEligibleChild) {
            indices.add(top.wordIndices[0]);
          }
        }
        continue;
      }
      if (!parenStack.length) {
        if (token.kind === "word" || token.kind === "number") {
          seenTopLevelToken = true;
        }
        continue;
      }
      const top = parenStack[parenStack.length - 1];
      if (!top.eligible) {
        continue;
      }
      if (token.kind === "number") {
        top.hasNumber = true;
      } else if (token.kind === "word") {
        top.wordIndices.push(j);
      }
    }
    defStart = i + 1;
  }

  return indices;
}

function collectTypeOffsetsInNonString(text: string, baseOffset: number, out: Array<[number, number]>): void {
  const tokens = tokenizeNonString(text);
  const typeIndices = typeWordIndices(tokens);
  for (let i = 0; i < tokens.length; i += 1) {
    if (!typeIndices.has(i)) {
      continue;
    }
    const token = tokens[i];
    if (token.kind !== "word" || kipKeywordSet.has(token.token)) {
      continue;
    }
    out.push([baseOffset + token.start, baseOffset + token.end]);
  }
}

function collectTypeOffsets(text: string): Array<[number, number]> {
  const out: Array<[number, number]> = [];
  let lastIndex = 0;
  let i = 0;
  let commentDepth = 0;
  let mode: "normal" | "comment" = "normal";

  while (i < text.length) {
    if (mode === "comment") {
      if (text[i] === "(" && text[i + 1] === "*") {
        commentDepth += 1;
        i += 2;
        continue;
      }
      if (text[i] === "*" && text[i + 1] === ")") {
        commentDepth -= 1;
        i += 2;
        if (commentDepth === 0) {
          lastIndex = i;
          mode = "normal";
        }
        continue;
      }
      i += 1;
      continue;
    }

    if (text[i] === "(" && text[i + 1] === "*") {
      collectTypeOffsetsInNonString(text.slice(lastIndex, i), lastIndex, out);
      commentDepth = 1;
      mode = "comment";
      i += 2;
      continue;
    }

    if (text[i] === "\"") {
      collectTypeOffsetsInNonString(text.slice(lastIndex, i), lastIndex, out);
      let j = i + 1;
      while (j < text.length) {
        if (text[j] === "\\") {
          j += 2;
          continue;
        }
        if (text[j] === "\"") {
          j += 1;
          break;
        }
        j += 1;
      }
      let end = j;
      const suffixMatch = text.slice(end).match(/^'?\p{L}+/u);
      if (suffixMatch) {
        end += suffixMatch[0].length;
      }
      i = end;
      lastIndex = end;
      continue;
    }

    i += 1;
  }

  if (mode === "normal") {
    collectTypeOffsetsInNonString(text.slice(lastIndex), lastIndex, out);
  }
  return out;
}

function applyTypeDecorations(editor: vscode.TextEditor): void {
  if (editor.document.languageId !== "kip") {
    return;
  }
  const decoration = ensureTypeDecoration();
  if (!typeHighlightEnabled()) {
    editor.setDecorations(decoration, []);
    return;
  }
  const text = editor.document.getText();
  if (text.length > maxProceduralChars()) {
    editor.setDecorations(decoration, []);
    return;
  }
  const offsets = collectTypeOffsets(text);
  const ranges = offsets.map(([start, end]) => new vscode.Range(
    editor.document.positionAt(start),
    editor.document.positionAt(end)
  ));
  editor.setDecorations(decoration, ranges);
}

function refreshVisibleTypeDecorations(): void {
  for (const editor of vscode.window.visibleTextEditors) {
    if (editor.document.languageId === "kip") {
      applyTypeDecorations(editor);
    }
  }
}

function scheduleTypeRefresh(): void {
  if (refreshTimer) {
    clearTimeout(refreshTimer);
  }
  refreshTimer = setTimeout(() => {
    refreshTimer = undefined;
    refreshVisibleTypeDecorations();
  }, 50);
}

function serverSettings() {
  return { command: resolveServerPath(), args: resolveServerArgs() };
}

type ServerSettings = ReturnType<typeof serverSettings>;

function sameServerSettings(left: ServerSettings, right: ServerSettings): boolean {
  return left.command === right.command && left.args.length === right.args.length
    && left.args.every((arg, index) => arg === right.args[index]);
}

class ServerProcess {
  private child: ChildProcess | undefined;
  private closed = Promise.resolve();
  private cancelWorkingDirectory: (() => void) | undefined;
  stopping = false;

  constructor(private settings: ServerSettings, private output: vscode.OutputChannel) {}

  async start(): Promise<StreamInfo> {
    // The library can restart after a lost transport while the old child still lives.
    this.killChild();
    await this.closed;
    if (this.stopping) {
      throw new Error("Kip language server startup cancelled");
    }
    const folder = vscode.workspace.workspaceFolders?.[0]?.uri;
    let cwd: string | undefined;
    if (folder?.scheme === "file") {
      const directory = fs.promises.lstat(folder.fsPath)
        .then((entry) => entry.isDirectory() ? folder.fsPath : undefined, () => undefined);
      const cancelled = new Promise<undefined>((resolve) => {
        this.cancelWorkingDirectory = () => resolve(undefined);
      });
      cwd = await Promise.race([directory, cancelled]);
      this.cancelWorkingDirectory = undefined;
    }
    if (this.stopping) {
      throw new Error("Kip language server startup cancelled");
    }
    const child = spawn(this.settings.command, [...this.settings.args, "--stdio"], { cwd });
    this.child = child;
    // Keep a closing child pipe's EPIPE from escaping the SDK's asynchronous
    // initialize write. The stdout close still rejects pending requests.
    const writer = new PassThrough();
    child.stdin.on("error", () => {
      writer.unpipe(child.stdin);
      writer.resume();
    });
    writer.pipe(child.stdin);
    child.stderr.on("data", (data: Buffer) => this.output.append(data.toString("utf8")));
    this.closed = new Promise<void>((resolve) => {
      const exited = () => {
        child.off("exit", exited);
        child.off("close", exited);
        this.child = undefined;
        // Release our streams even if another process inherited a pipe.
        writer.unpipe(child.stdin);
        writer.resume();
        child.stdin.destroy();
        child.stdout.destroy();
        child.stderr.destroy();
        resolve();
      };
      child.once("exit", exited);
      child.once("close", exited);
    });
    if (child.pid === undefined) {
      await once(child, "spawn");
    }
    return { reader: child.stdout, writer };
  }

  cancel(): void {
    this.stopping = true;
    this.cancelWorkingDirectory?.();
    this.killChild();
  }

  async finish(): Promise<void> {
    this.cancel();
    await this.closed;
  }

  private killChild(): void {
    const child = this.child;
    if (child && child.exitCode === null && child.signalCode === null && !child.killed) {
      child.kill("SIGKILL");
    }
  }
}

class KipLanguageClient extends LanguageClient {
  starting: Promise<void> | undefined;

  constructor(readonly process: ServerProcess, options: LanguageClientOptions) {
    super("kip", "Kip Language Server", () => process.start(), options);
  }

  override start(): Promise<void> {
    if (this.starting) {
      return this.starting;
    }
    const startup = super.start();
    this.starting = startup;
    const settled = () => { this.starting = undefined; };
    void startup.then(settled, () => {
      settled();
      this.process.cancel();
    });
    return startup;
  }

  override stop(timeout?: number): Promise<void> {
    // Failed initialization calls stop() before the SDK leaves Starting.
    // The owner closes the process, which rejects the pending initialize request.
    return this.state === State.Starting ? Promise.resolve() : super.stop(timeout);
  }

  override error(message: string, data?: unknown, showNotification?: boolean | "force"): void {
    super.error(message, data, this.process.stopping ? false : showNotification);
  }
}

type Server = ServerSettings & { client: KipLanguageClient; cancelled: boolean };

async function disposeClient(client: KipLanguageClient): Promise<void> {
  client.process.stopping = true;
  if (client.state === State.Starting) {
    client.process.cancel();
    await client.starting?.catch(() => undefined);
  }
  const wasRunning = client.isRunning();
  try {
    await client.dispose();
  } catch (error) {
    // A failed start can allocate diagnostics before disposal rejects.
    client.diagnostics?.dispose();
    if (wasRunning) {
      client.error("Kip language server did not shut down cleanly.", error, false);
    }
  } finally {
    await client.process.finish();
  }
}

function createLanguageServer(outputChannel: vscode.OutputChannel, watcher: vscode.FileSystemWatcher) {
  const clientOptions: LanguageClientOptions = {
    documentSelector: [
      { scheme: "file", language: "kip" },
      { scheme: "untitled", language: "kip" },
    ],
    diagnosticCollectionName: "kip-lsp",
    outputChannel,
    synchronize: { fileEvents: watcher },
  };
  let server: Server | undefined;
  let starting: Server | undefined;
  let queue = Promise.resolve();
  let closing = false;

  async function stopCurrent() {
    if (server) {
      const { client } = server;
      server = undefined;
      await disposeClient(client);
    }
  }

  function cancelStartup() {
    if (starting) {
      starting.cancelled = true;
      starting.client.process.cancel();
    }
  }

  function enqueue(operation: () => Promise<void>) {
    queue = queue.then(operation).catch((error: unknown) => {
      outputChannel.appendLine(`Language server operation failed: ${String(error)}`);
      if (!closing) {
        outputChannel.show(true);
      }
    });
    return queue;
  }

  return {
    restart(manual = false) {
      if (starting && (manual || !sameServerSettings(starting, serverSettings()))) {
        cancelStartup();
      }
      return enqueue(async () => {
        if (closing) {
          return;
        }
        let settings = serverSettings();
        if (server) {
          if (!manual && server.client.isRunning() && sameServerSettings(server, settings)) {
            return;
          }
          await stopCurrent();
          if (closing) {
            return;
          }
          settings = serverSettings();
        }
        const process = new ServerProcess(settings, outputChannel);
        const client: KipLanguageClient = new KipLanguageClient(process, {
          ...clientOptions,
          initializationFailedHandler: () => false,
          errorHandler: {
            error: (...args) => defaultHandler.error(...args),
            async closed() {
              if (client.starting) {
                // SDK 9 clears its startup promise on close. Let the failed
                // initialize settle it first so start() cannot return early.
                await client.starting.catch(() => undefined);
                return { action: CloseAction.DoNotRestart, handled: true };
              }
              return process.stopping ? { action: CloseAction.DoNotRestart, handled: true }
                : defaultHandler.closed();
            },
          },
        });
        const defaultHandler = client.createDefaultErrorHandler();
        const attempt = { ...settings, client, cancelled: false };
        starting = attempt;
        outputChannel.appendLine(`Starting kip-lsp: ${settings.command}`);
        try {
          await client.start();
        } catch (error) {
          await disposeClient(client);
          if (!attempt.cancelled && !closing) {
            outputChannel.appendLine(`Failed to start kip-lsp: ${String(error)}`);
            outputChannel.appendLine("Set kip.languageServerPath in user settings if kip-lsp is not on PATH.");
            outputChannel.show(true);
          }
          return;
        } finally {
          starting = undefined;
        }
        if (process.stopping || closing) {
          await disposeClient(client);
          return;
        }
        server = attempt;
        outputChannel.appendLine("kip-lsp started.");
        if (manual) {
          void vscode.window.showInformationMessage("Kip: language server restarted.");
        }
      });
    },
    stop() {
      closing = true;
      cancelStartup();
      return enqueue(stopCurrent);
    },
  };
}

export function activate(context: vscode.ExtensionContext): void {
  const outputChannel = vscode.window.createOutputChannel("Kip");
  const watcher = vscode.workspace.createFileSystemWatcher("**/*.kip");
  const languageServer = createLanguageServer(outputChannel, watcher);
  let shutdown: Promise<void> | undefined;
  const stop = () => shutdown ??= languageServer.stop().finally(() => {
    watcher.dispose();
    outputChannel.dispose();
  });
  stopLanguageServer = stop;
  // VS Code disposes subscriptions while the asynchronous deactivation runs.
  context.subscriptions.push({ dispose: () => { void stop(); } }, ensureTypeDecoration());
  context.subscriptions.push(
    vscode.commands.registerCommand("kip.goToDefinition", async () => {
      await vscode.commands.executeCommand("editor.action.revealDefinition");
    })
  );
  context.subscriptions.push(
    vscode.commands.registerCommand("kip.goToTypeDefinition", async () => {
      await vscode.commands.executeCommand("editor.action.goToTypeDefinition");
    })
  );
  context.subscriptions.push(
    vscode.commands.registerCommand("kip.showOutput", async () => {
      outputChannel.show(true);
    })
  );
  context.subscriptions.push(
    vscode.commands.registerCommand("kip.restartLanguageServer", () => languageServer.restart(true))
  );

  context.subscriptions.push(
    vscode.workspace.onDidChangeConfiguration((event) => {
      if (
        event.affectsConfiguration("kip.languageServerPath") ||
        event.affectsConfiguration("kip.languageServerArgs")
      ) {
        void languageServer.restart();
      }
      if (
        event.affectsConfiguration("kip.proceduralTypeHighlight.enabled") ||
        event.affectsConfiguration("kip.proceduralTypeHighlight.maxDocumentChars")
      ) {
        scheduleTypeRefresh();
      }
    })
  );

  context.subscriptions.push(
    vscode.window.onDidChangeVisibleTextEditors(() => {
      scheduleTypeRefresh();
    })
  );

  context.subscriptions.push(
    vscode.window.onDidChangeActiveTextEditor(() => {
      scheduleTypeRefresh();
    })
  );

  context.subscriptions.push(
    vscode.workspace.onDidChangeTextDocument((event) => {
      if (event.document.languageId === "kip") {
        scheduleTypeRefresh();
      }
    })
  );

  scheduleTypeRefresh();
  void languageServer.restart();
}

export async function deactivate(): Promise<void> {
  if (refreshTimer) {
    clearTimeout(refreshTimer);
    refreshTimer = undefined;
  }
  typeDecoration = undefined;
  const stop = stopLanguageServer;
  stopLanguageServer = undefined;
  await stop?.();
}
