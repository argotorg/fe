import fs from "node:fs";
import { createHost } from "../../../../examples/wasm/host.mjs";

const wasmPath = process.argv[2];
if (!wasmPath) throw new Error("usage: node host.mjs <module.wasm>");

const bytes = fs.readFileSync(wasmPath);
const host = createHost();
const { instance } = await WebAssembly.instantiate(bytes, host.imports);
host.bind(instance);
const { dispatch } = instance.exports;
if (typeof dispatch !== "function") {
  throw new Error("the module does not export dispatch");
}

const frame = (tag, delta) => (BigInt(delta) << 8n) | BigInt(tag);
let count = dispatch(0, frame(0xa5, 3));
if (count !== 3) throw new Error(`first call returned ${count}, expected 3`);

count = dispatch(count, frame(0xa5, 5));
if (count !== 8) throw new Error(`second call returned ${count}, expected 8`);

const unchanged = dispatch(count, frame(0xa4, 7));
if (unchanged !== 8) {
  throw new Error(`unknown tag returned ${unchanged}, expected unchanged state 8`);
}

if (dispatch(count, frame(0xa5, 7) | (1n << 40n)) !== 8) throw new Error("extra byte accepted");
if (dispatch(0, frame(0xa5, 0x12345678)) !== 0x12345678) throw new Error("incorrect byte order");

console.log("dispatch export: Add(3) -> 3, Add(5) -> 8, unknown tag -> 8");
