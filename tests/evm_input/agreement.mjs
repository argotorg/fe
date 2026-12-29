// Change one fact at a time in disposable ingots. The public message and the
// checker stay fixed while the provider, protocol or handler changes.
import assert from "node:assert/strict"
import { spawnSync } from "node:child_process"
import { mkdir, mkdtemp, readdir, readFile, rmdir, unlink, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { fileURLToPath } from "node:url"
import { call, deploy, localChain, word } from "./local.mjs"

const base = fileURLToPath(new URL("./", import.meta.url))
const target = join(base, "../../target")
const fe = process.env.FE ?? "fe"

function invoke(...args) {
    const { status, stdout, stderr, error } = spawnSync(
        fe, ["--color", "never", ...args], { encoding: "utf8" },
    )
    if (error) throw error
    const output = stdout + stderr
    assert.doesNotMatch(output, /panicked|internal compiler error/)
    return { status, output }
}

function edit(source, before, after) {
    assert.equal(source.split(before).length, 2, "expected one edit site for " + before)
    return source.replace(before, () => after)
}

// This filesystem returns EAGAIN on attempts to remove nonempty directories.
// Remove the fixture files first, without following symlinks.
async function removeFixture(path) {
    for (const file of await readdir(path, { withFileTypes: true })) {
        const child = join(path, file.name)
        if (file.isDirectory()) await removeFixture(child)
        else await unlink(child)
    }
    await rmdir(path)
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
    async function check(title, source, diagnostic) {
        await writeFile(subject, source)
        const { status, output } = invoke("check", join(tmp, "agreement"))
        if (diagnostic) {
            assert.equal(status, 1, output)
            assert.match(output, diagnostic)
        } else {
            assert.equal(status, 0, output)
        }
        console.log(title + (diagnostic ? " rejected" : " accepted"))
    }

    await check("method reorder", edit(start, "Get(Get),\n    Mix(Mix)", "Mix(Mix),\n    Get(Get)"))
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

    // The declarations still agree. Only the value flow through the body
    // changed. Require the independent execution check to expose the mistake.
    await check("reversed constructor arguments", edit(start,
        "append<Init>(values, init(b.value()))", "append<Init>(init(b.value()), values)"))
    const out = join(tmp, "out")
    const build = invoke("build", "--backend", "sonatina", "-O", "2", "--emit",
        "bytecode,runtime-bytecode", "--out-dir", out, join(tmp, "protocol"))
    assert.equal(build.status, 0, build.output)
    await localChain(async () => {
        const input = "df5f8908" + word(2) + word(7) + word(1)
        for (const [name, expected] of [
            ["OrdinaryCounter", 281], ["NamedCounter", 182], ["GeneratedCounter", 281],
        ]) {
            const { to } = await deploy(out, name)
            assert.equal(await call(to, input), "return 0x" + word(expected), name)
        }
    })
    console.log("independent EVM call distinguished the wrong argument order")
} finally {
    await removeFixture(tmp)
}
