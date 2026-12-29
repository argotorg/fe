// Change one fact at a time in disposable ingots. The public message and the
// checker stay fixed while the provider, protocol or handler changes.
import assert from "node:assert/strict"
import { spawnSync } from "node:child_process"
import { mkdir, mkdtemp, readFile, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { fileURLToPath } from "node:url"
import { call, deploy, localChain, word } from "./local.mjs"
import { invoke, removeFixture } from "./fixtures.mjs"
import { stageRawControl } from "./raw-control.mjs"
import { checkOrders, privateOrder, testProjections } from "./private-order.mjs"
import { loadChecker } from "./flow/host.mjs"

const base = fileURLToPath(new URL("./", import.meta.url))
const target = join(base, "../../target")

function edit(source, before, after) {
    assert.equal(source.split(before).length, 2, "expected one edit site for " + before)
    return source.replace(before, () => after)
}

// Test every substitution of a different suggested definition. Even a
// definition with a matching signature must belong to the observed call.
function testOffsets(check, program, hints) {
    const positions = Array.from({ length: hints.length / 4 }, (_, i) => hints.readUInt32BE(4 * i))
    const altered = Buffer.from(hints)
    let total = 0
    for (const [i, position] of positions.entries()) {
        for (const replacement of new Set([...positions, position + 1, 0, 0xffffffff])) {
            if (replacement === position) continue
            altered.writeUInt32BE(replacement, 4 * i)
            assert.notEqual(check(program, altered), 0, "accepted wrong offset in slot " + i)
            total++
        }
        altered.writeUInt32BE(position, 4 * i)
    }
    assert.equal(check(program, hints, Math.floor(program.length / 2)), 0)
    console.log("Wasm rejected " + total + " changed offsets and accepted a different buffer split")
}

await mkdir(target, { recursive: true })
const tmp = await mkdtemp(join(target, "counter-agreement-"))
try {
    for (const name of ["public", "protocol", "agreement"]) {
        await mkdir(join(tmp, name, "src"), { recursive: true })
        const files = ["fe.toml", "src/lib.fe"]
        if (name === "agreement") files.push("src/schema.fe")
        for (const file of files) {
            await writeFile(join(tmp, name, file), await readFile(join(base, name, file)))
        }
    }
    const subject = join(tmp, "protocol/src/lib.fe")
    const start = await readFile(subject, "utf8")
    function expectCheck(title, dir, diagnostic) {
        const { status, output } = invoke("check", dir)
        if (diagnostic) {
            assert.equal(status, 1, output)
            assert.match(output, diagnostic)
        } else {
            assert.equal(status, 0, output)
        }
        console.log(title + (diagnostic ? " rejected" : " accepted"))
    }
    async function check(title, source, diagnostic) {
        await writeFile(subject, source)
        expectCheck(title + " (declarations)", join(tmp, "agreement"), diagnostic)
    }

    const flow = join(tmp, "flow")
    const portable = join(tmp, "portable")
    const wasm = join(tmp, "wasm")
    for (const dir of [flow, portable]) {
        await mkdir(join(dir, "src/flow"), { recursive: true })
        for (const file of ["flow.fe", "methods.fe", "flow/raw.fe"]) {
            await writeFile(join(dir, "src", file), await readFile(join(base, "flow/src", file)))
        }
    }
    await writeFile(join(flow, "fe.toml"), await readFile(join(base, "flow/fe.toml.in")))
    await writeFile(join(flow, "src/lib.fe"), await readFile(join(base, "flow/src/lib.fe")))
    await writeFile(join(portable, "src/lib.fe"), await readFile(join(base, "flow/wasm.fe")))
    await writeFile(join(portable, "fe.toml"), '[ingot]\nname = "check_entries"\nversion = "0.1.0"\n')
    const module = invoke("build", "--backend", "wasm", "--emit", "wasm", "--out-dir", wasm, portable)
    assert.equal(module.status, 0, module.output)
    const replay = await loadChecker(wasm)
    const ir = join(flow, "program.sona")
    const hints = join(flow, "sites.bin")
    async function expectFlow(title, diagnostic, verdict) {
        const result = replay(await readFile(ir), await readFile(hints))
        assert.equal(result, verdict, title + " Wasm verdict " + result)
        expectCheck(title + " (Wasm and compile time)", flow, diagnostic)
    }
    async function lower(name, diagnostic, verdict = 0) {
        const out = join(tmp, name)
        const build = invoke("build", "--backend", "sonatina", "-O", "0", "--emit",
            "ir,bytecode,runtime-bytecode", "--out-dir", out, join(tmp, "protocol"))
        assert.equal(build.status, 0, build.output)
        await writeFile(ir, await readFile(join(out, "both_counters.sona")))
        const index = spawnSync(process.execPath, [
            join(base, "sites.mjs"), ir, hints, "3420692594", "3747580168", "1833756220",
        ], { encoding: "utf8" })
        assert.equal(index.status, 0, index.stderr)
        await expectFlow(name, diagnostic, verdict)
        return out
    }

    await lower("original")
    // The first 15 words locate the three entries and shared readers.
    // Each 18-word row contains the named and fallback handler offsets.
    const index = await readFile(hints)
    testOffsets(replay, await readFile(ir), index)
    await writeFile(hints, index.subarray(0, index.length - 4))
    await expectFlow("incomplete evidence", /missing, extra or misplaced verification rows/, 1)
    const offset = (row, column) => 4 * (15 + row * 18 + column)
    testProjections(replay, await readFile(ir), index, offset)
    async function wrongTarget(title, from, to, diagnostic, verdict) {
        const altered = Buffer.from(index)
        assert.notEqual(index.readUInt32BE(from), index.readUInt32BE(to))
        altered.writeUInt32BE(index.readUInt32BE(from), to)
        await writeFile(hints, altered)
        await expectFlow(title, diagnostic, verdict)
    }
    await wrongTarget("another method's handler", offset(0, 6), offset(1, 6),
        /cannot verify handler argument order/, 9)
    await wrongTarget("same method's handler from the other route", offset(1, 6), offset(1, 16),
        /cannot verify actor handler and helper/, 14)

    await check("method reorder", edit(start, "Get(Get),\n    Mix(Mix)", "Mix(Mix),\n    Get(Get)"))
    await lower("reordered")
    const position = /name differs from the public field at this position/
    await check("request order", edit(start,
        "pub a: u32, pub b: u32", "pub b: u32, pub a: u32"), position)
    await check("generated field order", edit(start,
        'append<Fields>(fields, quote fields { ${name}: ${ty} })',
        'append<Fields>(quote fields { ${name}: ${ty} }, fields)'), position)
    await check("field width", edit(edit(start,
        "pub delta: u32", "pub delta: u64"),
        "add(msg_value.delta)", "add(msg_value.delta as u32)"),
        /type differs from the public field at this position/)
    const selector = /selector differs from the public method/
    await check("both generated selectors", edit(start,
        'sol("add(uint32)")', 'sol("increase(uint32)")'), selector)
    await check("actor selector alone", edit(start,
        "<entry::ActorMethods::Get as MsgVariant<Sol>>::SELECTOR",
        "<entry::ActorMethods::Add as MsgVariant<Sol>>::SELECTOR"), selector)

    // These variants preserve the declarations and break different calls.
    await check("swapped handler arguments", edit(start,
        "mix(m.a, m.b, m.c)", "mix(m.b, m.a, m.c)"))
    await lower("handler", /cannot verify handler argument order/, 9)
    await check("reversed constructor arguments", edit(start,
        "append<Init>(values, init(b.value()))", "append<Init>(init(b.value()), values)"))
    const constructor = await lower("constructor", /cannot verify receiver argument order/, 7)
    await check("rotated fields", privateOrder(start, false))
    const rotation = await lower("rotation", /cannot verify receiver argument order/, 7)
    await check("inverse handler", privateOrder(start, true))
    const restored = await lower("inverse", /handler restores argument order but the request fields changed/, 16)
    // Reset the protocol. Only a private copy of the permissive decoder
    // generator now changes, so the raw case is independent of the named one.
    await stageRawControl(tmp)
    await check("reversed actor word offsets", start)
    const offsets = await lower("offsets", /cannot verify actor word offsets or field order/, 13)
    await localChain(async () => {
        await checkOrders(rotation, false)
        await checkOrders(restored, true)
        const input = "df5f8908" + word(2) + word(7) + word(1)
        for (const [out, changed] of [[constructor, "NamedCounter"], [offsets, "GeneratedCounter"]]) {
            for (const name of ["OrdinaryCounter", "NamedCounter", "GeneratedCounter"]) {
                const { to } = await deploy(out, name)
                const expected = name === changed ? 182 : 281
                assert.equal(await call(to, input), "return 0x" + word(expected), name)
            }
            console.log(changed + " returned 182 and both controls returned 281")
        }
    })
} finally {
    await removeFixture(tmp)
}
