// Build every reference and edited program with the same compiler and settings.
import assert from "node:assert/strict"
import { copyFile, mkdir, mkdtemp, readFile, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { fileURLToPath } from "node:url"
import { invoke, removeFixture } from "./fixtures.mjs"
import { build, prepareChecker } from "./image/build.mjs"
import { exercise, exerciseExtra } from "./image/calls.mjs"
import { loadChecker, readImage } from "./image/host.mjs"
import { rejectEarly, variants } from "./image/variants.mjs"
import { localChain } from "./local.mjs"

const base = fileURLToPath(new URL("./", import.meta.url))
const target = join(base, "../../target")

// These tiny programs exercise rejection paths independently of Fe codegen.
function unsupported(verify, runtime) {
    const prefix = bytes => verify(Buffer.concat([Buffer.from(bytes), runtime]), runtime)
    assert.equal(prefix([0x60]), 1, "truncated push")
    assert.equal(prefix([0x55]), 1, "unsupported storage operation")
    assert.equal(prefix([0x50, 0]), 200, "stack underflow")
    assert.equal(prefix([0x5b, 0x5f, 0x56]), 200, "nonterminating path")
    assert.equal(prefix([0x60, 4, 0x56, 0x60, 0x5b, 0]), 200, "jump into an immediate")
    assert.equal(prefix([0x60, 3, 0x56]), 200, "jump into the runtime suffix")
    assert.equal(prefix(Array(1025).fill(0)), 1, "oversized executable prefix")
}

// The endpoints belong to the types of the partial results. A valid
// regrouping may change the evaluation tree while preserving the coverage.
async function checkPieces(ct) {
    const path = join(ct, "src/lib.fe")
    const source = await readFile(path, "utf8")
    const combined = "FIRST.followed_by(SECOND).followed_by(THIRD.followed_by(PAID))"
    assert.equal(source.split(combined).length, 2)
    const mismatch = /expected `Piece<.*but `Piece</
    const controls = [
        ["FIRST.followed_by(THIRD.followed_by(PAID))", mismatch],
        ["FIRST.followed_by(SECOND).followed_by(SECOND).followed_by(THIRD.followed_by(PAID))", mismatch],
        ["FIRST.followed_by(SECOND)", mismatch],
        ["Piece { subject: FIRST.subject, verdict: 0 }", /`verdict` is not visible/],
        ["FIRST.followed_by(SECOND.followed_by(THIRD.followed_by(PAID)))", null],
    ]
    for (const [expression, diagnostic] of controls) {
        await writeFile(path, source.replace(combined, expression))
        const result = invoke("check", ct)
        assert.equal(result.status, diagnostic ? 1 : 0, result.output)
        if (diagnostic) assert.match(result.output, diagnostic)
    }
    await writeFile(path, source)
    console.log("Fe accepted regrouping and refused gaps, overlaps, partial coverage and a fabricated verdict")
}

// Matching endpoints do not authorize a piece or a whole proof for
// different creation bytes, even when the runtime suffix is unchanged.
async function checkSubjects(ct, creation) {
    const manifest = join(ct, "fe.toml")
    const path = join(ct, "src/lib.fe")
    const config = await readFile(manifest, "utf8")
    const original = await readFile(path, "utf8")
    const source = original.replace("const FIRST:", `const fn other() -> Inputs<Asset> uses (Assets) {
    Inputs { creation: open("other.bin"), runtime: open("runtime.bin"), split: open("split.bin") }
}

const FIRST:`)
    const mixed = source.replace("Piece<15, 27> uses (Assets) = check::inspect(inputs())",
        "Piece<15, 27> uses (Assets) = check::inspect(other())")
    const relabeled = source.replace("check::finish(\n    inputs(),", "check::finish(\n    other(),")
    assert.notEqual(mixed, source)
    assert.notEqual(relabeled, source)
    await writeFile(manifest, config.replace("assets = [", 'assets = ["other.bin", '))
    await writeFile(path, mixed)
    await writeFile(join(ct, "other.bin"), creation)
    const same = invoke("check", ct)
    assert.equal(same.status, 0, same.output)

    const changed = Buffer.from(creation)
    changed[0] ^= 1
    await writeFile(join(ct, "other.bin"), changed)
    for (const check of [mixed, relabeled]) {
        await writeFile(path, check)
        const result = invoke("check", ct)
        assert.equal(result.status, 1, result.output)
        assert.match(result.output, /checked images differ/)
    }
    await writeFile(manifest, config)
    await writeFile(path, original)
    console.log("Fe accepted equal image bytes at two paths and refused substitution at a join and at the final check")
}

await mkdir(target, { recursive: true })
const tmp = await mkdtemp(join(target, "entry-image-"))
try {
    const { ct, wasm } = await prepareChecker(tmp, join(base, "image"), "check_image")
    const verify = await loadChecker(wasm)
    const results = []

    async function test(name, source, contract, valid, split, guard) {
        const dir = join(tmp, "out", name)
        build("--backend", "sonatina", "-O", "2", "--emit", "bytecode,runtime-bytecode",
            "--out-dir", dir, source)
        const creation = await readImage(join(dir, contract + ".bin"))
        const runtime = await readImage(join(dir, contract + ".runtime.bin"))
        const verdict = verify(creation, runtime)
        if (valid) assert.equal(verdict, 0, name)
        else assert.ok(verdict >= 100 && verdict < 176, name + " verdict " + verdict)

        await writeFile(join(ct, "creation.bin"), creation)
        await writeFile(join(ct, "runtime.bin"), runtime)
        if (split) {
            const hint = Buffer.from(split, "hex")
            assert.equal(verdict, valid ? 0 : 127)
            assert.equal(verify(creation, runtime, hint), guard && valid ? 227 : verdict)
            if (guard) assert.equal(verify(creation, runtime, Buffer.from(guard, "hex")), 227)
            assert.equal(verify(creation, runtime, Buffer.alloc(4)), 227)
            assert.equal(verify(creation, runtime, Buffer.alloc(3)), 1)
            assert.equal(verify(creation, runtime, Buffer.alloc(5)), 1)
            for (const delta of [-1, 1]) {
                const wrong = Buffer.alloc(4)
                wrong.writeUInt32BE(hint.readUInt32BE() + delta)
                assert.equal(verify(creation, runtime, wrong), 227)
            }
            await writeFile(join(ct, "split.bin"), Buffer.alloc(4))
            const coarse = invoke("check", ct)
            assert.equal(coarse.status, 1, coarse.output)
            assert.match(coarse.output, /entry image check is inconclusive/)
            console.log(name + " was inconclusive with an unrelated suggestion in both evaluators")
        }
        await writeFile(join(ct, "split.bin"), Buffer.alloc(0))
        const checked = invoke("check", ct)
        assert.equal(checked.status, valid ? 0 : 1, checked.output)
        if (!valid) assert.match(checked.output, /entry image has a different outcome/)
        if (name === "planned") {
            await checkPieces(ct)
            await checkSubjects(ct, creation)
        }
        results.push({ name, dir, contract, creation, runtime, verdict, split, guard })
        console.log(name + " checked at compile time and in Wasm, verdict " + verdict)
    }

    for (const [name, contract] of [["planned", "PlannedAnswer"], ["manual", "ManualAnswer"],
        ["generated", "GeneratedAnswer"]]) {
        await test(name, join(base, "roots", name), contract, true)
    }
    unsupported(verify, results[0].runtime)
    assert.equal(verify(results[0].creation, results[1].runtime), 1, "wrong runtime image")

    // The variant directories are at the same depth as the original ingot
    // so all three dependencies resolve to the very same source trees.
    const original = join(base, "roots/generated")
    const start = await readFile(join(original, "src/lib.fe"), "utf8")
    async function stageVariant(name, source) {
        const dir = join(tmp, "variants", name)
        await mkdir(join(dir, "src"), { recursive: true })
        await copyFile(join(original, "fe.toml"), join(dir, "fe.toml"))
        await writeFile(join(dir, "src/lib.fe"), source)
        return dir
    }
    const edits = variants(start)
    for (const { name, source, valid, split, guard } of edits) {
        await test(name, await stageVariant(name, source), "GeneratedAnswer", valid, split, guard)
    }

    // Moving the extra method can change the comparison tree. Build the
    // actual provider at both endpoints and in every gap in the public keys.
    const extra = edits.find(item => item.name === "unlisted")
    const checks = []
    for (const [key, row, guards] of [["00000000", 3], ["01020304", 3], ["12345601", 11],
        ["15161718", 11], ["20212223", 19], ["700d0e0f", 27], ["eeeeeeee", 35], ["ffffffff", 35],
        ["720df00d", 27, ["600df00d", "610df00e", "650dfe55", "700d1234"]]]) {
        let source = extra.source.replace("0x" + extra.split, "0x" + key)
        assert.notEqual(source, extra.source)
        if (guards) source = rejectEarly(source, guards)
        const dir = join(tmp, "extra", key)
        build("--backend", "sonatina", "-O", "2", "--emit", "bytecode,runtime-bytecode",
            "--out-dir", dir, await stageVariant("extra-" + key, source))
        const creation = await readImage(join(dir, "GeneratedAnswer.bin"))
        const runtime = await readImage(join(dir, "GeneratedAnswer.runtime.bin"))
        assert.equal(verify(creation, runtime), (guards ? 200 : 100) + row, key)
        assert.equal(verify(creation, runtime, Buffer.from(key, "hex")), 100 + row, key)
        if (guards) {
            await writeFile(join(ct, "creation.bin"), creation)
            await writeFile(join(ct, "runtime.bin"), runtime)
            await writeFile(join(ct, "split.bin"), Buffer.alloc(0))
            const limited = invoke("check", ct)
            assert.equal(limited.status, 1, limited.output)
            assert.match(limited.output, /entry image check is inconclusive/)
            console.log("Four cuts left the fifth comparison inconclusive in both evaluators")
        }
        checks.push({ key, dir, row })
    }
    await localChain(async () => {
        for (const result of results) await exercise(result)
        for (const check of checks) await exerciseExtra(check)
    })
} finally {
    await removeFixture(tmp)
}
