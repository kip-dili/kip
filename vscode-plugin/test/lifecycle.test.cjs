const assert = require('node:assert/strict');
const { EventEmitter } = require('node:events');
const fs = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const vm = require('node:vm');
const { PassThrough } = require('node:stream');

const { Trace } = require('vscode-jsonrpc');
const State = { Stopped: 1, Starting: 3, Running: 2 };
const extensionPath = process.env.KIP_VSCODE_TEST_EXTENSION
  ?? path.join(__dirname, '../out/extension.js');
const extension = fs.readFileSync(extensionPath, 'utf8');

function deferred() {
  let resolve, reject;
  const promise = new Promise((onResolve, onReject) => {
    resolve = onResolve;
    reject = onReject;
  });
  return { promise, resolve, reject };
}

function observe(operation) {
  const outcome = { state: 'pending' };
  outcome.done = Promise.resolve(operation).then(
    () => { outcome.state = 'fulfilled'; },
    (error) => { outcome.state = 'rejected'; outcome.error = error; },
  );
  return outcome;
}

function event() {
  const listeners = new Set();
  return {
    subscribe(listener) {
      listeners.add(listener);
      return { dispose: () => listeners.delete(listener) };
    },
    fire(data) {
      for (const listener of [...listeners]) listener(data);
    },
  };
}

function fakeExtension() {
  const context = { subscriptions: [] };
  const configuration = event();
  const commands = new Map();
  const settings = new Map([['kip.languageServerPath', '/test/kip-lsp']]);
  const workspaceSettings = new Map();
  const clientEvents = [];
  const clients = [];
  const children = [];
  const watchers = [];
  const diagnostics = [];
  const messages = { error: [], info: [], warning: [], output: [] };
  const controls = { holdStarts: false, holdStops: false, holdChildExits: false, workingDirectory: undefined };
  const disposable = () => ({ dispose() {} });
  const output = {
    disposed: false,
    lateMessages: 0,
    appendLine(line) {
      if (this.disposed) this.lateMessages++;
      messages.output.push(line);
    },
    append() {},
    show() {},
    dispose() { this.disposed = true; },
  };

  function spawn(command, args) {
    assert.ok(children.every((child) => child.closed), 'old child exited before spawning a replacement');
    const child = new EventEmitter();
    Object.assign(child, {
      command, args: args.slice(0, -1),
      pid: children.length + 1, killed: false, exitCode: null, signalCode: null, closed: false,
      stdin: new PassThrough(), stdout: new PassThrough(), stderr: new PassThrough(),
      complete() {
        if (this.closed) return;
        this.closed = true;
        this.exitCode = this.killed ? null : 0;
        this.signalCode = this.killed ? 'SIGKILL' : null;
        this.emit('close');
      },
      kill(signal) {
        assert.equal(signal, 'SIGKILL');
        this.killed = true;
        if (!controls.holdChildExits) queueMicrotask(() => this.complete());
        return true;
      },
    });
    children.push(child);
    return child;
  }

  class LanguageClient {
    constructor(id, _name, server, options) {
      this.id = id;
      this.serverOptions = server;
      this.options = options;
      this.outputChannel = options.outputChannel;
      this.status = 'initial';
      this.trace = Trace.Off;
      clients.push(this);
    }

    start() {
      if (this.status === 'starting' || this.status === 'running') return this.startupPromise;
      if (this.status === 'stopping' || this.status === 'failed') {
        return Promise.reject(new Error(`Started client in state ${this.status}`));
      }
      this.status = 'starting';
      this.diagnostics = { disposed: false, dispose() { this.disposed = true; } };
      diagnostics.push(this.diagnostics);
      this.startupPromise = this.serverOptions().then(({ reader }) => {
        const child = children.find(({ stdout }) => stdout === reader);
        this.child = child;
        this.server = { command: child.command, args: child.args };
        const operation = deferred();
        clientEvents.push({ action: 'start', client: this, operation });
        const exited = () => operation.reject(new Error('child exited during startup'));
        if (child.closed) exited();
        else if (!controls.holdStarts) operation.resolve();
        child.once('close', exited);
        return operation.promise.finally(() => child.off('close', exited));
      }).then(
        () => {
          this.status = 'running';
          this.refreshTrace();
          this.traceListener = configuration.subscribe(() => this.refreshTrace());
        },
        (error) => { this.status = 'failed'; throw error; },
      );
      return this.startupPromise;
    }

    stop() {
      if (this.status === 'initial' || this.status === 'stopped') return Promise.resolve();
      if (this.status === 'stopping') return this.stopping;
      if (this.status !== 'running') {
        clientEvents.push({ action: 'invalid stop', client: this });
        return Promise.reject(new Error(`Stopped client in state ${this.status}`));
      }
      this.status = 'stopping';
      this.traceListener.dispose();
      this.diagnostics.dispose();
      const operation = deferred();
      clientEvents.push({ action: 'stop', client: this, operation });
      this.stopping = operation.promise.then(() => this.child.complete())
        .finally(() => { this.status = 'stopped'; });
      if (!controls.holdStops) operation.resolve();
      return this.stopping;
    }

    dispose() {
      return this.stop();
    }

    get state() {
      if (this.status === 'starting') return State.Starting;
      return this.isRunning() ? State.Running : State.Stopped;
    }

    isRunning() { return this.status === 'running'; }

    createDefaultErrorHandler() { return { error: () => ({}), closed: () => ({}) }; }
    error() {}

    refreshTrace() {
      this.trace = Trace.fromString(settings.get(`${this.id}.trace.server`) ?? 'off');
    }

    async setTrace(trace) {
      this.trace = trace;
    }
  }

  const vscode = {
    workspace: {
      getConfiguration(section) {
        return {
          get: (key, fallback) => workspaceSettings.get(`${section}.${key}`)
            ?? settings.get(`${section}.${key}`) ?? fallback,
          inspect: (key) => ({
            globalValue: settings.get(`${section}.${key}`),
            workspaceValue: workspaceSettings.get(`${section}.${key}`),
          }),
        };
      },
      get workspaceFolders() {
        return controls.workingDirectory ? [{ uri: { scheme: 'file', fsPath: '/test' } }] : [];
      },
      createFileSystemWatcher() {
        const watcher = {
          disposed: false,
          dispose() { this.disposed = true; },
          onDidCreate: disposable,
          onDidChange: disposable,
          onDidDelete: disposable,
        };
        watchers.push(watcher);
        return watcher;
      },
      onDidChangeConfiguration: configuration.subscribe,
      onDidChangeTextDocument: disposable,
    },
    window: {
      visibleTextEditors: [],
      createOutputChannel: () => output,
      createTextEditorDecorationType: disposable,
      onDidChangeVisibleTextEditors: disposable,
      onDidChangeActiveTextEditor: disposable,
      showErrorMessage: record('error'),
      showInformationMessage: record('info'),
      showWarningMessage: record('warning'),
    },
    commands: {
      registerCommand(name, handler) {
        commands.set(name, handler);
        return { dispose: () => commands.delete(name) };
      },
    },
    ThemeColor: class {},
  };

  function record(kind) {
    return async (message) => { messages[kind].push(message); };
  }

  const exports = {};
  const mocks = new Map([
    ['vscode', vscode],
    ['fs', { ...fs, promises: { lstat: () => controls.workingDirectory.promise } }],
    ['node:child_process', { spawn }],
    ['vscode-languageclient/node', { CloseAction: { DoNotRestart: 1 }, LanguageClient, State, Trace }],
  ]);
  vm.runInNewContext(extension, {
    require: (name) => mocks.get(name) ?? require(name),
    exports, process, console: { ...console, log() {} },
    setTimeout: (callback, delay) => setTimeout(callback, delay).unref(),
    clearTimeout,
  }, { filename: extensionPath });

  return {
    activate: () => exports.activate(context),
    deactivate: () => exports.deactivate(),
    disposeContext: async () => {
      await Promise.all(context.subscriptions.map((subscription) => subscription.dispose()));
    },
    change(key, value, scope = settings) {
      scope.set(key, value);
      configuration.fire({ affectsConfiguration: (name) => name === key });
    },
    workspaceSettings,
    restart: () => commands.get('kip.restartLanguageServer')(),
    get successCount() {
      return messages.info.filter((message) => /language server restarted/i.test(message)).length;
    },
    get activeServers() {
      return clients.filter((client) => ['running', 'starting', 'stopping'].includes(client.status))
        .map((client) => client.server);
    },
    get activeSelector() { return clients.findLast((client) => client.isRunning())?.options.documentSelector; },
    get activeTrace() { return clients.findLast((client) => client.isRunning())?.trace; },
    messages, watchers, controls, clientEvents, children, diagnostics, output,
  };
}

const turn = () => new Promise(setImmediate);

test('a failed manual restart never reports success and can be retried', async () => {
  const fixture = fakeExtension();
  await fixture.activate();
  fixture.controls.holdStarts = true;
  const failedRestart = observe(fixture.restart());
  await turn();
  const pendingSuccess = fixture.successCount;
  const attempt = fixture.clientEvents.findLast(({ action }) => action === 'start');
  attempt.operation.reject(new Error('intentional startup failure'));
  await failedRestart.done;
  await turn();
  const failedSuccess = fixture.successCount;

  fixture.controls.holdStarts = false;
  const retry = observe(fixture.restart());
  await retry.done;
  assert.deepEqual({
    pendingSuccess,
    failedSuccess,
    reportedFailure: fixture.messages.output.some((line) => line.includes('intentional startup failure')),
    retry: retry.state,
    finalSuccess: fixture.successCount,
    running: fixture.activeServers.length,
    liveDiagnostics: fixture.diagnostics.filter((collection) => !collection.disposed).length,
  }, {
    pendingSuccess: 0, failedSuccess: 0, reportedFailure: true,
    retry: 'fulfilled', finalSuccess: 1, running: 1, liveDiagnostics: 1,
  });
});

test('successful restarts reuse the watcher and deactivation disposes it', async () => {
  const fixture = fakeExtension();
  await fixture.activate();
  await fixture.restart();
  await fixture.restart();
  await turn();
  const activeAfterRestarts = fixture.activeServers.length;
  const deactivation = fixture.deactivate();
  await fixture.disposeContext();
  await deactivation;
  assert.deepEqual({
    activeAfterRestarts,
    activeAfterDeactivation: fixture.activeServers.length,
    allocatedWatchers: fixture.watchers.length,
    openWatchers: fixture.watchers.filter((watcher) => !watcher.disposed).length,
    liveDiagnostics: fixture.diagnostics.filter((collection) => !collection.disposed).length,
    outputDisposed: fixture.output.disposed,
  }, {
    activeAfterRestarts: 1, activeAfterDeactivation: 0,
    allocatedWatchers: 1, openWatchers: 0, liveDiagnostics: 0, outputDisposed: true,
  });
});

test('configuration changes during shutdown leave one server with the latest settings', async () => {
  const fixture = fakeExtension();
  await fixture.activate();
  fixture.controls.holdStops = true;
  fixture.change('kip.languageServerPath', '/test/first');
  await turn();
  fixture.change('kip.languageServerPath', '/test/latest');
  fixture.change('kip.languageServerArgs', ['--latest']);
  await turn();
  fixture.controls.holdStops = false;
  const interruptedStop = fixture.clientEvents.find(({ action }) => action === 'stop');
  assert.ok(interruptedStop, 'the first path change began a shutdown');
  interruptedStop.operation.resolve();
  await turn();
  const active = fixture.activeServers.map(({ command, args }) => [command, Array.from(args)]);
  assert.deepEqual(active, [['/test/latest', ['--latest']]]);
});

test('a trace-only configuration change updates tracing without replacing the client', async () => {
  const fixture = fakeExtension();
  await fixture.activate();
  fixture.change('kip.trace.server', 'verbose');
  await turn();
  assert.deepEqual({
    starts: fixture.clientEvents.filter(({ action }) => action === 'start').length,
    stops: fixture.clientEvents.filter(({ action }) => action === 'stop').length,
    trace: fixture.activeTrace,
  }, { starts: 1, stops: 0, trace: Trace.Verbose });
});

test('deactivation during startup leaves no late server process', async () => {
  const fixture = fakeExtension();
  fixture.controls.holdStarts = true;
  fixture.controls.holdChildExits = true;
  const activation = observe(fixture.activate());
  await turn();
  const deactivation = observe(fixture.deactivate());
  await fixture.disposeContext();
  await turn();
  const attempt = fixture.clientEvents.find(({ action }) => action === 'start');
  assert.ok(attempt, 'activation began a server startup');
  const outputDisposedDuringStartup = fixture.output.disposed;
  const watcherDisposedDuringStartup = fixture.watchers[0].disposed;
  attempt.operation.resolve();
  await Promise.all([activation.done, deactivation.done]);
  assert.deepEqual({
    deactivation: deactivation.state,
    invalidStops: fixture.clientEvents.filter(({ action }) => action === 'invalid stop').length,
    active: fixture.activeServers.length,
    outputDisposedDuringStartup,
    watcherDisposedDuringStartup,
    lateMessages: fixture.output.lateMessages,
  }, {
    deactivation: 'fulfilled', invalidStops: 0, active: 0,
    outputDisposedDuringStartup: false, watcherDisposedDuringStartup: false, lateMessages: 0,
  });
});

test('a never-initializing child exits before startup with corrected settings', async () => {
  const fixture = fakeExtension();
  fixture.controls.holdStarts = true;
  fixture.controls.holdChildExits = true;
  fixture.activate();
  await turn();

  const [unresponsive] = fixture.children;
  fixture.controls.holdStarts = false;
  fixture.change('kip.languageServerPath', '/test/replacement');
  await turn();
  assert.equal(unresponsive.killed, true);
  assert.equal(fixture.children.length, 1);

  unresponsive.complete();
  await turn();
  assert.equal(fixture.children.length, 2);
  assert.equal(fixture.children[1].command, '/test/replacement');
  assert.ok(!fixture.messages.output.some((line) => line.includes('Failed to start')));
  await fixture.deactivate();
  assert.ok(fixture.children.every((child) => child.closed));
});

test('configuration cancels startup before a delayed working directory check completes', async () => {
  const fixture = fakeExtension();
  const directory = deferred();
  fixture.controls.workingDirectory = directory;
  fixture.activate();
  await turn();
  assert.equal(fixture.children.length, 0);

  fixture.controls.workingDirectory = undefined;
  fixture.change('kip.languageServerPath', '/test/replacement');
  await turn();
  assert.deepEqual(fixture.children.map(({ command }) => command), ['/test/replacement']);
  directory.resolve({ isDirectory: () => true });
  await turn();
  assert.equal(fixture.children.length, 1);
  await fixture.deactivate();
});

test('a restart reaps the old child when graceful shutdown fails', async () => {
  const fixture = fakeExtension();
  fixture.activate();
  await turn();
  fixture.controls.holdStops = true;
  const restart = fixture.restart();
  await turn();
  fixture.controls.holdStops = false;
  fixture.clientEvents.find(({ action }) => action === 'stop').operation.reject(new Error('shutdown timed out'));
  await restart;

  assert.equal(fixture.children.length, 2);
  assert.equal(fixture.children[0].signalCode, 'SIGKILL');
  assert.equal(fixture.activeServers.length, 1);
  assert.equal(fixture.successCount, 1);
  await fixture.deactivate();
});

test('workspace path and arguments cannot replace global process settings', async () => {
  const fixture = fakeExtension();
  await fixture.activate();
  fixture.change('kip.languageServerPath', '/test/from-workspace', fixture.workspaceSettings);
  fixture.change('kip.languageServerArgs', ['--from-workspace'], fixture.workspaceSettings);
  await turn();
  assert.deepEqual(fixture.activeServers.map(({ command, args }) => [command, Array.from(args)]), [
    ['/test/kip-lsp', []],
  ]);
  assert.equal(fixture.clientEvents.filter(({ action }) => action === 'start').length, 1);
});

test('the client registers file and untitled Kip documents', async () => {
  const fixture = fakeExtension();
  await fixture.activate();
  await turn();
  assert.deepEqual(Array.from(fixture.activeSelector, ({ scheme, language }) => `${scheme}:${language}`).sort(), [
    'file:kip', 'untitled:kip',
  ]);
});
