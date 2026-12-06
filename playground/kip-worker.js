import { WASI, File, PreopenDirectory, ConsoleStdout, Fd } from "https://esm.sh/@bjorn3/browser_wasi_shim@0.4.2";

const encoder = new TextEncoder();
let wasmModule;

class InteractiveStdin extends Fd {
  constructor(signal, buffer) {
    super();
    this.signal = signal ? new Int32Array(signal) : null;
    this.buffer = buffer ? new Uint8Array(buffer) : null;
    this.pending = new Uint8Array();
    this.offset = 0;
  }

  fd_fdstat_get() {
    const fdstat = {
      write_bytes(view, offset) {
        view.setUint8(offset, 2);
        view.setUint16(offset + 2, 0, true);
        view.setBigUint64(offset + 8, 0n, true);
        view.setBigUint64(offset + 16, 0n, true);
      },
    };
    return { ret: 0, fdstat };
  }

  fd_read(len) {
    if (!this.signal || !this.buffer) {
      return { ret: 0, data: new Uint8Array() };
    }

    if (this.offset < this.pending.length) {
      const end = Math.min(this.pending.length, this.offset + len);
      const chunk = this.pending.slice(this.offset, end);
      this.offset = end;
      return { ret: 0, data: chunk };
    }

    Atomics.store(this.signal, 0, 1);
    postMessage({ type: "stdin-request" });
    Atomics.wait(this.signal, 0, 1);

    if (this.signal[0] !== 2) {
      return { ret: 0, data: new Uint8Array() };
    }

    const length = this.signal[1];
    const next = this.buffer.slice(0, length);
    this.pending = next;
    this.offset = 0;
    this.signal[0] = 0;
    this.signal[1] = 0;

    if (this.pending.length === 0) {
      return { ret: 0, data: new Uint8Array() };
    }

    const end = Math.min(this.pending.length, len);
    const chunk = this.pending.slice(0, end);
    this.offset = end;
    return { ret: 0, data: chunk };
  }
}

function loadWasmModule() {
  if (!wasmModule) {
    wasmModule = (async () => {
      const response = await fetch("./kip-playground.wasm");
      if (!response.ok) throw new Error(`Could not load Kip (${response.status}).`);
      if (response.headers.get("Content-Type") === "application/wasm") {
        return WebAssembly.compileStreaming(response);
      }
      return WebAssembly.compile(await response.arrayBuffer());
    })().catch((error) => {
      wasmModule = undefined;
      throw error;
    });
  }
  return wasmModule;
}

async function runWasm({ args, source, signal, buffer }) {
  const files = new Map([["main.kip", new File(encoder.encode(source))]]);
  const stdin = new InteractiveStdin(signal, buffer);
  const stdout = ConsoleStdout.lineBuffered((line) => postMessage({ type: "stdout", line }));
  const stderr = ConsoleStdout.lineBuffered((line) => postMessage({ type: "stderr", line }));
  const wasi = new WASI(args, [], [stdin, stdout, stderr, new PreopenDirectory("/", files)]);
  const instance = await WebAssembly.instantiate(await loadWasmModule(), {
    wasi_snapshot_preview1: wasi.wasiImport,
  });
  wasi.start(instance);
}

self.addEventListener("message", async (event) => {
  const message = event.data || {};
  if (message.type === "preload") {
    try {
      await loadWasmModule();
      postMessage({ type: "preloaded" });
    } catch (error) {
      postMessage({ type: "preload-error", error: String(error) });
    }
  } else if (message.type === "run") {
    try {
      await runWasm(message);
      postMessage({ type: "exit" });
    } catch (error) {
      postMessage({ type: "error", error: String(error) });
    }
  }
});
