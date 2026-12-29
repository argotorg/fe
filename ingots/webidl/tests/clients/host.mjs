// Run with node host.mjs webidl_clients.wasm webidl_clients.manifest.json.
import assert from "node:assert/strict";
import { readFileSync } from "node:fs";

const submit = ["gpu_queue__submit", 1, 3];
const map = ["gpu_buffer__map_async", 2, 1, 0n, 64n];
const unmap = ["gpu_buffer__unmap", 2];
const release = [
  ["gpu_command_buffer__release", 3],
  ["gpu_buffer__release", 2],
  ["gpu_queue__release", 1],
];
const events = [
  ["event_target__add_event_listener", 10, 1, 99],
  ["event__prevent_default", 20],
  ["html_element__focus", 30, 1],
  ["event_target__remove_event_listener", 10, 1, 99],
  ["event_target__release", 10],
  ["event__release", 20],
  ["html_element__release", 30],
];

const mod = await WebAssembly.compile(readFileSync(process.argv[2]));
const gpu = [submit, map, unmap, ...release];
const manifest = JSON.parse(readFileSync(process.argv[3], "utf8"));
const imports = manifest.imports.filter(({ name }) => name !== "__fe_revert");
const calls = [...gpu, ...events];
assert.equal(imports.length, calls.length);
const trace = [];
const env = {
  __fe_revert() { assert.fail("unexpected guest revert"); },
};
for (const [name, ...args] of calls) {
  const entry = imports.find((item) => item.name === "webidl__" + name);
  assert.equal(entry.module, "env");
  assert.deepEqual(entry.type, {
    params: args.map((value) => typeof value === "bigint" ? "i64" : "i32"),
    results: name === "gpu_buffer__map_async" ? ["i32"] : [],
  }, name);
  env["webidl__" + name] = (...args) => {
    trace.push([name, ...args]);
    if (name === "gpu_buffer__map_async") return 1;
  };
}
const { exports: client } = await WebAssembly.instantiate(mod, { env });

assert.equal(client.run_gpu(2, 64n), 4);
assert.deepEqual(trace.splice(0), gpu);
// A busy queue must still release the three owned handles.
assert.equal(client.run_gpu(3, 64n), 0);
assert.deepEqual(trace.splice(0), release);
assert.equal(client.run_events(), 1);
assert.deepEqual(trace, events);
