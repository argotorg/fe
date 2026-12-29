// Run the same ordered scan over different worker partitions and shader layouts.
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import fs from "node:fs";
import { once } from "node:events";
import { join } from "node:path";
import {
  isMainThread,
  parentPort,
  Worker,
  workerData,
} from "node:worker_threads";

const ORDER = 27;
const ID = 21;

function instance(module) {
  return new WebAssembly.Instance(module).exports;
}

// Workers keep their local prefixes until the outer scan supplies the offsets.
async function worker({ module, bytes, block, plain }) {
  const { scan4, scan_word, combine } = instance(module);
  const scan = plain ? scan_word : scan4;
  const rows = [];
  for (let start = 0; start < bytes.length; start += block) {
    const length = Math.min(block, bytes.length - start);
    let word = 0;
    for (let i = 0; i < length; i++) word |= bytes[start + i] << (8 * i);
    rows.push(scan(word, length));
  }
  const offsets = once(parentPort, "message");
  parentPort.postMessage(rows.map((row) => row >>> 20));
  const [starts] = await offsets;
  assert.equal(starts.length, rows.length);
  const prefixes = [];
  for (let i = 0; i < bytes.length; i++) {
    const row = Math.floor(i / block);
    const local = (rows[row] >>> (5 * (i % block))) & 31;
    prefixes.push(combine(starts[row], local));
  }
  parentPort.postMessage(prefixes);
}

// Check all functions on three states, including ones unreachable in valid JSON.
function operation(combine) {
  const table = Array.from({ length: ORDER ** 2 }, (_, i) =>
    combine(Math.floor(i / ORDER), i % ORDER),
  );
  const op = (a, b) => table[ORDER * a + b];
  for (let a = 0; a < ORDER; a++) {
    assert.equal(op(ID, a), a);
    assert.equal(op(a, ID), a);
    for (let b = 0; b < ORDER; b++) {
      assert.ok(op(a, b) >= 0 && op(a, b) < ORDER);
      for (let c = 0; c < ORDER; c++)
        assert.equal(op(op(a, b), c), op(a, op(b, c)));
    }
  }
  assert.notEqual(op(10, 15), op(15, 10));
  return table;
}

// This oracle updates three independent cursors, without using the table.
function reference(bytes) {
  const states = [0, 1, 2];
  const encode = () => states[0] + 3 * states[1] + 9 * states[2];
  const before = [];
  for (const byte of bytes) {
    before.push(encode());
    for (const i of states.keys()) {
      if (states[i] === 2) states[i] = 1;
      else if (byte === 34) states[i] = 1 - states[i];
      else if (states[i] === 1 && byte === 92) states[i] = 2;
    }
  }
  return { before, total: encode() };
}

// A quote, a backslash and an ordinary byte represent all transitions.
// Try every block of up to four bytes, including unfinished strings.
// Bytes above the length contain quotes so a missing length check is visible.
function checkBlocks({ scan4, scan_word }) {
  const classes = [34, 92, 97];
  let checked = 0;
  for (let n = 0; n <= 4; n++) {
    for (let i = 0; i < 3 ** n; i++) {
      const bytes = Buffer.alloc(4, 34);
      for (let j = 0; j < n; j++)
        bytes[j] = classes[Math.floor(i / 3 ** j) % 3];
      const { before, total } = reference(bytes.subarray(0, n));
      let expected = total << 20;
      for (let j = 0; j < 4; j++)
        expected |= (before[j] ?? total) << (5 * j);
      for (const scan of [scan4, scan_word])
        assert.equal(scan(bytes.readUInt32LE(), n), expected);
      checked++;
    }
  }
  console.log(`Function and actor matched the serial reader on ${checked} blocks.`);
}

// Place both escaped and closing quotes at worker and workgroup boundaries.
// The final block is short for both the two- and four-byte partitions.
function fixture() {
  const bytes = Buffer.alloc(1019, 97);
  bytes.write('["', 0);
  bytes.write('"]', bytes.length - 2);
  for (const [at, run] of [
    [4, 1],
    [64, 2],
    [204, 3],
    [256, 5],
    [340, 1],
    [408, 6],
    [612, 7],
    [680, 8],
    [816, 1],
    [960, 9],
  ]) {
    bytes.fill(92, at - run, at);
    bytes.write(run % 2 ? '"' : '","', at);
  }
  JSON.parse(bytes.toString());
  return bytes;
}

function words(values) {
  const result = Buffer.alloc(values.length * 4);
  values.forEach((value, i) => result.writeUInt32LE(value, 4 * i));
  return result;
}

// In one pass each output reads the preceding pass, never a neighbor
// already updated in this pass. Earlier blocks compose on the left.
function scanPasses(input, combine) {
  let previous = input;
  for (let step = 1; step < input.length; step *= 2) {
    previous = previous.map((value, i) =>
      i < step ? value : combine(previous[i - step], value),
    );
  }
  return previous;
}

function dispatch(dir, emitter, runner, lanes, table, input, expected) {
  const run = (bin, ...args) =>
    execFileSync(bin, args.map(String), { stdio: "inherit" });
  run(emitter, dir, lanes, ORDER, input.length);
  fs.writeFileSync(join(dir, "input.bin"), words(input));
  fs.writeFileSync(join(dir, "expected.bin"), words(expected));
  for (let i = 0; i < Math.log2(input.length); i++) {
    const file = join(dir, String(i));
    fs.writeFileSync(file + ".params", words(table));
    run("llvm-as", file + ".ll", "-o", file + ".bc");
    run(
      "llc",
      "-march=nvptx64",
      "-mcpu=sm_80",
      file + ".bc",
      "-o",
      file + ".ptx",
    );
    assert.match(fs.readFileSync(file + ".ptx", "utf8"), /\.entry\s+scan_step/);
  }
  run(runner, dir);
  const actual = fs.readFileSync(join(dir, "actual.bin"));
  assert.equal(actual.length, input.length * 4);
  return input.map((_, i) => actual.readUInt32LE(i * 4));
}

async function runProfile(
  module,
  profile,
  bytes,
  oracle,
  table,
  emitter,
  runner,
  scratch,
) {
  const { schedule, combine } = instance(module);
  const plan = schedule(profile);
  if (!plan) throw new Error("no compatible scan");
  const block = plan & 7;
  const plain = Boolean(plan & 8);
  const workers = (plan >>> 4) & 255;
  const lanes = (plan >>> 12) & 255;
  const slots = plan >>> 20;
  const count = Math.ceil(bytes.length / block);
  assert.ok(block > 0 && block <= 4 && workers > 0 && count < slots);
  const cut = (i) => Math.floor((i * count) / workers);
  const pool = Array.from({ length: workers }, (_, i) => {
    const part = bytes.subarray(cut(i) * block, cut(i + 1) * block);
    if (i) {
      assert.equal(bytes[cut(i) * block - 1], 92);
      assert.equal(part[0], 34);
    }
    const thread = new Worker(new URL(import.meta.url), {
      workerData: { module, bytes: part, block, plain },
    });
    return { thread, totals: once(thread, "message") };
  });
  try {
    const totals = (await Promise.all(pool.map((w) => w.totals))).flat(2);
    assert.equal(totals.length, count);
    const input = Array(slots).fill(ID);
    input.splice(1, count, ...totals);
    let accumulated = ID;
    const serial = input.map(
      (value) => (accumulated = combine(accumulated, value)),
    );
    let offsets = serial;
    if (lanes) {
      offsets = emitter
        ? dispatch(
            fs.mkdtempSync(join(scratch, "steps-")),
            emitter,
            runner,
            lanes,
            table,
            input,
            serial,
          )
        : scanPasses(input, combine);
      assert.deepEqual(offsets, serial);
    }
    assert.equal(offsets[count], oracle.total);
    const parts = await Promise.all(
      pool.map(async ({ thread }, i) => {
        const answer = once(thread, "message");
        thread.postMessage(offsets.slice(cut(i), cut(i + 1)));
        return (await answer)[0];
      }),
    );
    const actual = parts.flat();
    assert.equal(actual.length, bytes.length);
    actual.forEach((x, i) =>
      assert.equal(x, oracle.before[i], "prefix at byte " + i),
    );
    console.log({
      leaf: plain ? "function" : "actor",
      workers,
      block,
      lanes,
      groups: lanes ? slots / lanes : 0,
      passes: lanes ? Math.log2(slots) : 0,
      execution: !lanes ? "serial" : emitter ? "external" : "local passes",
      matchedBytes: actual.length,
    });
  } finally {
    await Promise.all(pool.map(({ thread }) => thread.terminate()));
  }
}

async function main(args) {
  if (args.length !== 1 && args.length !== 4)
    throw new Error(
      "usage: node host.mjs MODULE.wasm [EMITTER RUNNER DIRECTORY]",
    );
  const [wasm, emitter, runner, scratch] = args;
  const module = await WebAssembly.compile(fs.readFileSync(wasm));
  const api = instance(module);
  checkBlocks(api);
  const { parser_plan } = api;
  assert.deepEqual(
    [0, 1, 2, 3, 4].map((i) => parser_plan(i)),
    [41, 40, 21, 0, 255],
  );
  const table = operation(api.combine);
  console.log("Identity, closure and all 19683 associativity cases passed.");
  const bytes = fixture();
  const oracle = reference(bytes);
  assert.equal(oracle.total % 3, 0);
  await assert.rejects(
    runProfile(module, 4, bytes, oracle, table),
    /no compatible scan/,
  );
  for (const profile of [0, 1, 2, 3, 5])
    await runProfile(
      module,
      profile,
      bytes,
      oracle,
      table,
      emitter,
      runner,
      scratch,
    );
}

if (isMainThread) await main(process.argv.slice(2));
else await worker(workerData);
