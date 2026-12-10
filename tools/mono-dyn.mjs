// ^ticket(1007): Fumola's runtime compiled to Wasm, with compiled bodies linked to it while the program runs, as a page
// would link them: the runtime is one instance (its memory holds the values and the DCG); each body is a module of its
// own, assembled from the text the compiler makes (wabt), importing the runtime's exported operations, and set into a
// shared function table that the runtime calls through (a small dispatcher module, call_indirect). Node, as a stand-in
// for a browser: the same WebAssembly API, and WASI for the runtime's files and clock.
//
//   FUMOLA_JIT=1 FUMOLA_MONO_DYN=1 node tools/mono-dyn.mjs <fumola-mono.wasm> eval <program> -i <files...>
//   FUMOLA_JIT=0 ... the same runtime interpreting (the browser hybrid, as Fumola runs in a page today)
//
// The runtime must be built with its operations exported (RUSTFLAGS=-Zexport-executable-symbols), as for the monolith.
// Needs the npm package wabt (tools/package.json).
import { readFileSync } from "node:fs";
import { WASI } from "node:wasi";
import { argv, env, exit, stderr } from "node:process";
import { Worker, isMainThread, workerData } from "node:worker_threads";
import wabtInit from "wabt";
let workerArgs = null;

// The runtime recurses deeply, and compiled Wasm runs on the thread's own stack. A main thread told by --stack-size
// that it has more stack than the OS gave it segfaults; a worker gets the stack it asks for (MONO_DYN_STACK_MB), as a
// page would run this in a worker too.
if (isMainThread && env.MONO_DYN_MAIN) {
  // (diagnosis) on the main thread, with whatever stack node was given (--stack-size)
  workerArgs = argv.slice(2);
  await main();
} else if (isMainThread) {
  const w = new Worker(new URL(import.meta.url), {
    workerData: { args: argv.slice(2) }, env,
    resourceLimits: { stackSizeMb: Number(env.MONO_DYN_STACK_MB || 1024) },
  });
  w.on("error", (e) => { stderr.write("mono-dyn: " + ((e && e.stack) || e) + "\n"); exit(1); });
  w.on("exit", (code) => exit(code));
} else {
  await main();
}
async function main() {
const [wasmPath, ...args] = workerArgs || workerData.args;
if (!wasmPath) {
  stderr.write("usage: node tools/mono-dyn.mjs <fumola-mono.wasm> eval <program> -i <files...>\n");
  exit(2);
}
const wabt = await wabtInit();
const FEATURES = { tail_call: true, multi_value: true, reference_types: true, bulk_memory: true, sign_extension: true, sat_float_to_int: true };
const assemble = (name, text) => {
  const m = wabt.parseWat(name, text, FEATURES);
  try {
    return m.toBinary({}).buffer;
  } finally {
    m.destroy();
  }
};

// the table of bodies: body i's `run` at 2i, its `entry` (when it has one) at 2i + 1
const table = new WebAssembly.Table({ element: "anyfunc", initial: 0 });
const dispatcher = new WebAssembly.Instance(new WebAssembly.Module(assemble("dispatcher.wat", `(module
  (import "env" "table" (table 0 funcref))
  (type $run (func (result i64)))
  (type $entry (func (param i64) (result i64)))
  (func (export "jit_run") (param $id i32) (param $has i32) (param $a i64) (result i64)
    (if (result i64) (local.get $has)
      (then (call_indirect (type $entry) (local.get $a) (i32.add (i32.shl (local.get $id) (i32.const 1)) (i32.const 1))))
      (else (call_indirect (type $run) (i32.shl (local.get $id) (i32.const 1)))))))`)), { env: { table } });

let rt = null;
const decoder = new TextDecoder();
let compiled = 0, failed = 0;
const jit_compile = (ptr, len) => {
  try {
    const text = decoder.decode(new Uint8Array(rt.exports.memory.buffer, ptr, len));
    const module = new WebAssembly.Module(assemble(`body${compiled}.wat`, text));
    const ops = {};
    for (const imp of WebAssembly.Module.imports(module)) {
      const f = rt.exports["fumola_" + imp.name];
      if (imp.module !== "fumola" || typeof f !== "function") throw new Error("no runtime export for " + imp.module + "." + imp.name);
      ops[imp.name] = f;
    }
    const body = new WebAssembly.Instance(module, { fumola: ops });
    const id = table.length >> 1;
    table.grow(2);
    table.set(2 * id, body.exports.run);
    if (body.exports.entry) table.set(2 * id + 1, body.exports.entry);
    compiled++;
    return id;
  } catch (e) {
    failed++;
    if (env.FUMOLA_MONO_DYN_VERBOSE) stderr.write("mono-dyn: a body did not link: " + e.message + "\n");
    return -1;
  }
};

// The system interface: a JS one (the default) with the program's files in memory,
// as a page has no file system (the files read here, once, by path: every -i file and the --edit file)
let wasi, code;
const runtime = new WebAssembly.Module(readFileSync(wasmPath));
// (node's own, node:wasi, segfaulted once a few module files had been opened: run 48599xxxxxx's diagnosis; the shim is
// the default, as a page would use it too; MONO_DYN_WASI=node for node's)
if (env.MONO_DYN_WASI !== "node") {
  const shim = await import("@bjorn3/browser_wasi_shim");
  const root = new Map();
  const files = [];
  for (let i = 0; i < args.length; i++) {
    if (args[i] === "-i") { for (let j = i + 1; j < args.length && args[j] !== "--edit"; j++) files.push(args[j]); }
    if (args[i] === "--edit") files.push(args[i + 1]);
  }
  for (const path of files) {
    const parts = path.split("/").filter((x) => x && x !== ".");
    let dir = root;
    for (const p of parts.slice(0, -1)) {
      if (!dir.has(p)) dir.set(p, new shim.Directory(new Map()));
      dir = dir.get(p).contents;
    }
    dir.set(parts[parts.length - 1], new shim.File(readFileSync(path)));
  }
  const out = (w) => shim.ConsoleStdout.lineBuffered((line) => w.write(line + "\n"));
  const fds = [new shim.OpenFile(new shim.File(new Uint8Array())), out(process.stdout), out(process.stderr), new shim.PreopenDirectory(".", root)];
  wasi = new shim.WASI(["fumola-mono", ...args], Object.entries(env).map(([k, v]) => `${k}=${v}`), fds);
  rt = new WebAssembly.Instance(runtime, { wasi_snapshot_preview1: wasi.wasiImport, jitbodies: { jit_run: dispatcher.exports.jit_run, jit_compile } });
  code = wasi.start(rt);
} else {
  wasi = new WASI({ version: "preview1", args: ["fumola-mono", ...args], env, preopens: { ".": "." }, returnOnExit: true });
  rt = new WebAssembly.Instance(runtime, { wasi_snapshot_preview1: wasi.wasiImport, jitbodies: { jit_run: dispatcher.exports.jit_run, jit_compile } });
  code = wasi.start(rt);
}
if (env.FUMOLA_MONO_DYN_VERBOSE) stderr.write(`mono-dyn: ${compiled} bodies linked, ${failed} not\n`);
// let the worker's output drain, then end with the program's code
process.exitCode = code ?? 0;
}
