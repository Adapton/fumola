// ^ticket(1007): Fumola's runtime compiled to Wasm, with compiled bodies linked to it while the program runs, as a page
// would link them: the runtime is one instance (its memory holds the values and the DCG); each body is a module of its
// own, assembled from the text the compiler makes (wabt), importing the runtime's exported operations, and set into a
// shared function table that the runtime calls through (a small dispatcher module, call_indirect). Node, as a stand-in
// for a browser: the same WebAssembly API, and WASI for the runtime's files and clock.
//
//   FUMOLA_JIT=1 FUMOLA_MONO_DYN=1 node --stack-size=... tools/mono-dyn.mjs <fumola-mono.wasm> eval <program> -i <files...>
//   FUMOLA_JIT=0 ... the same runtime interpreting (the browser hybrid, as Fumola runs in a page today)
//
// The runtime must be built with its operations exported (RUSTFLAGS=-Zexport-executable-symbols), as for the monolith.
// Needs the npm package wabt (tools/package.json).
import { readFileSync } from "node:fs";
import { WASI } from "node:wasi";
import { argv, env, exit, stderr } from "node:process";
import wabtInit from "wabt";

const [, , wasmPath, ...args] = argv;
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

const wasi = new WASI({ version: "preview1", args: ["fumola-mono", ...args], env, preopens: { ".": "." }, returnOnExit: true });
const runtime = new WebAssembly.Module(readFileSync(wasmPath));
rt = new WebAssembly.Instance(runtime, {
  wasi_snapshot_preview1: wasi.wasiImport,
  jitbodies: { jit_run: dispatcher.exports.jit_run, jit_compile },
});
const code = wasi.start(rt);
if (env.FUMOLA_MONO_DYN_VERBOSE) stderr.write(`mono-dyn: ${compiled} bodies linked, ${failed} not\n`);
exit(code ?? 0);
