import assert from "node:assert/strict"
import { readFile, writeFile } from "node:fs/promises"

// These offsets are untrusted hints for the independent Fe checker.
const [input, output, ...args] = process.argv.slice(2)
assert.ok(input && output && args.length,
    "usage: node sites.mjs INPUT.sona OUTPUT.bin DECIMAL_SELECTOR [DECIMAL_SELECTOR...]")

const selectors = new Set()
for (const arg of args) {
    const selector = Number(arg)
    assert.ok(arg && !/[^0-9]/.test(arg) && selector <= 0xffffffff,
        `invalid unsigned 32-bit decimal selector ${JSON.stringify(arg)}`)
    assert.ok(!selectors.has(selector), `duplicate selector ${selector}`)
    selectors.add(selector)
}

const functions = new Map()
const objects = new Map()
let current
let offset = 0
// Latin-1 preserves a one-to-one mapping between string indices and bytes.
for (const line of (await readFile(input, "latin1")).split("\n")) {
    const object = /^object @([A-Za-z0-9_]+) \{$/.exec(line)
    if (object) {
        assert.ok(!objects.has(object[1]), "duplicate object " + object[1])
        objects.set(object[1], offset)
    }
    if (line.startsWith("func ")) {
        current = undefined
        if (/^func (?:inline\(always\) )?private /.test(line)) {
            const header = /^func (?:inline\(always\) )?private %([A-Za-z0-9_]+)\(.*\{\s*$/.exec(line)
            assert.ok(header, `malformed private function header at byte ${offset}`)
            const [, name] = header
            assert.ok(!functions.has(name), `duplicate private function %${name}`)
            current = { name, offset, calls: [], lines: [] }
            functions.set(name, current)
        }
    } else if (current && line.trim() === "}") {
        current.closed = true
        current = undefined
    } else if (current) {
        current.lines.push(line.trim())
        const call = /^[ \t]+(?:[^=;]+=[ \t]*)?call\b(.*)$/.exec(line.trimEnd())
        if (call) current.calls.push(call[1])
    }
    offset += line.length + 1
}

function find(name) {
    const site = functions.get(name)
    assert.ok(site, `missing private function %${name}`)
    assert.ok(site.closed, `unterminated private function %${name}`)
    assert.ok(site.offset <= 0xffffffff, `offset for %${name} exceeds unsigned 32-bit range`)
    return site
}

function follow(caller, pattern, role) {
    const matches = []
    for (const call of caller.calls) {
        const operand = /^[ \t]+%([A-Za-z0-9_]+)(?=[ \t;])/.exec(call)
        assert.ok(operand, `malformed callee operand in %${caller.name}`)
        if (pattern.test(operand[1])) matches.push(operand[1])
    }
    assert.ok(matches.length, `missing ${role} call in %${caller.name}`)
    assert.equal(matches.length, 1, `ambiguous ${role} calls in %${caller.name}`)
    return find(matches[0])
}

function decoder(abi) {
    const args = follow(abi, /^decode_runtime_args__/, "input decoder")
    const checked = follow(args, /^decode_from_prechecked_head__/, "checked head")
    return [args, checked, follow(checked, /__decode_from__/, "record decoder")]
}

// Propose the last call. Fe still checks every instruction leading to it,
// including any extra call that the fragment does not support.
const lastCall = caller => follow({ ...caller, calls: caller.calls.slice(-1) }, /./, "terminal")
// The table in enter need not have the order of the requirements. Fe checks
// the complete table and the link from every key to its proposed dispatcher.
function actorRows() {
    const { lines } = find("enter")
    const table = lines.find(line => line.startsWith("br_table ") && line.includes(".i32 "))
    assert.ok(table, "missing actor selector table")
    const rows = new Map()
    for (const [, key, label] of table.matchAll(/\((-?\d+)\.i32 (block\d+)\)/g)) {
        const block = lines.indexOf(label + ":")
        assert.ok(block >= 0, "missing actor case " + label)
        const call = /= call %([A-Za-z0-9_]+) /.exec(lines[block + 1])
        assert.ok(call, "missing actor dispatch in " + label)
        rows.set(Number(key) >>> 0, find(call[1]))
    }
    return rows
}

const routes = actorRows()
const hints = Buffer.alloc((15 + selectors.size * 18) * 4)
let cursor = 0
for (const name of ["OrdinaryCounter", "NamedCounter", "GeneratedCounter"]) {
    assert.ok(objects.has(name), "missing object " + name)
    cursor = hints.writeUInt32BE(objects.get(name), cursor)
    cursor = hints.writeUInt32BE(find("contract_runtime_root_" + name).offset, cursor)
}
for (const name of ["contract_recv_abi_GeneratedCounter_fallback",
    "__GeneratedCounter_recv_0_0", "enter", "sol_decode_perm_init",
    "sol_decode_perm_field", "sol_cursor_slice", "impl_trait_u32__decode_permissive__g82c9",
    "abort__g82c9", "abort__gbb94"]) {
    cursor = hints.writeUInt32BE(find(name).offset, cursor)
}
for (const selector of selectors) {
    const ordinaryAbi = find(`contract_recv_abi_OrdinaryCounter_${selector}`)
    const ordinaryReceiver = follow(ordinaryAbi, /^__OrdinaryCounter_recv_/, "ordinary receiver")
    const ordinaryLeaf = lastCall(ordinaryReceiver)

    const namedAbi = find(`contract_recv_abi_NamedCounter_${selector}`)
    const namedReceiver = follow(namedAbi, /^__NamedCounter_recv_/, "named receiver")
    const send = follow(namedReceiver, /^send__/, "send")
    const handle = follow(send, /__handle(?:_|$)/, "handle")
    const namedLeaf = lastCall(handle)

    const dispatch = routes.get(selector)
    assert.ok(dispatch, "missing actor route " + selector)
    const decode = follow(dispatch, /__decode_permissive__/, "actor decoder")
    const actor = follow(dispatch, /__handle(?:_|$)/, "actor handler")
    for (const site of [ordinaryAbi, ordinaryReceiver, ordinaryLeaf,
        namedAbi, namedReceiver, send, handle, namedLeaf, ...decoder(ordinaryAbi), ...decoder(namedAbi),
        dispatch, decode, actor, lastCall(actor)]) {
        cursor = hints.writeUInt32BE(site.offset, cursor)
    }
}
assert.equal(cursor, hints.length)
await writeFile(output, hints)
