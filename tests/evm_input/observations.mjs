// Check the emitted counter images with the same Fe rules in both evaluators.
// Deploy the examples separately to compare their exact observable behavior.
import assert from "node:assert/strict"
import { copyFile, mkdir, mkdtemp, readFile, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { fileURLToPath } from "node:url"
import { invoke, removeFixture } from "./fixtures.mjs"
import { build, prepareChecker } from "./image/build.mjs"
import { readImage } from "./image/host.mjs"
import { localChain } from "./local.mjs"
import { exerciseChange, exerciseCounter, exercisePanic } from "./observations/calls.mjs"
import { diagnostic, loadCounter } from "./observations/host.mjs"
import { checkSubjects, exerciseSubjects } from "./observations/subjects.mjs"
import { checkCoefficients, panicVariants, variations } from "./observations/variants.mjs"

const base = fileURLToPath(new URL("./", import.meta.url))
const target = join(base, "../../target")
const names = ["OrdinaryCounter", "NamedCounter", "GeneratedCounter"]

function expected(variant, name) {
    if (variant === "swap") return name === "OrdinaryCounter" ? 0 : 219
    return { current: 0, store: 219, reply: 319, wrap: 414, restored: 0, early: 414, "write-first": 0 }[variant]
}

await mkdir(target, { recursive: true })
const tmp = await mkdtemp(join(target, "counter-observations-"))
try {
    const { ct, wasm } = await prepareChecker(tmp, join(base, "observations"), "check_counter", ["linear.fe"])
    const verify = await loadCounter(wasm)
    const checked = new Map()

    async function inspect(creation, runtime, wanted, label) {
        const key = creation.toString("hex") + ":" + runtime.toString("hex")
        if (checked.has(key)) {
            assert.equal(checked.get(key), wanted, label)
            console.log(label + " matches a checked pair byte for byte")
            return
        }
        const verdict = verify(creation, runtime)
        assert.equal(verdict, wanted, label)
        await writeFile(join(ct, "creation.bin"), creation)
        await writeFile(join(ct, "runtime.bin"), runtime)
        const result = invoke("check", ct)
        assert.equal(result.status, wanted ? 1 : 0, result.output)
        if (wanted) assert.ok(result.output.includes(diagnostic(wanted)), result.output)
        checked.set(key, verdict)
        console.log(label + " agreed at compile time and in Wasm, verdict " + verdict)
    }

    for (const pkg of ["public", "protocol"]) {
        await mkdir(join(tmp, pkg, "src"), { recursive: true })
        await copyFile(join(base, pkg, "fe.toml"), join(tmp, pkg, "fe.toml"))
    }
    await copyFile(join(base, "public/src/lib.fe"), join(tmp, "public/src/lib.fe"))
    const current = await readFile(join(base, "protocol/src/lib.fe"), "utf8")
    const programs = { current, ...variations(current) }
    const panics = []
    let changes = 0
    for (const [variant, program] of Object.entries(programs)) {
        const out = join(tmp, "out", variant)
        await writeFile(join(tmp, "protocol/src/lib.fe"), program)
        build("--backend", "sonatina", "-O", "2", "--emit", "bytecode,runtime-bytecode",
            "--out-dir", out, join(tmp, "protocol"))
        for (const name of names) {
            const creation = await readImage(join(out, name + ".bin"))
            const runtime = await readImage(join(out, name + ".runtime.bin"))
            await inspect(creation, runtime, expected(variant, name), variant + " " + name)
            if (variant === "current" && name === "OrdinaryCounter") {
                await checkSubjects(ct, creation, runtime, verify)
            }
            if (variant !== "current" || name === "OrdinaryCounter") continue
            changes += checkCoefficients(verify, creation, runtime)
            if (name === "GeneratedCounter") {
                for (const { label, init, body, verdict, selector, code } of panicVariants(creation, runtime)) {
                    await inspect(init, body, verdict, label)
                    assert.equal(verify(init, runtime), 1, "inconsistent deployed code")
                    const dir = join(tmp, "out", label)
                    await mkdir(dir, { recursive: true })
                    await writeFile(join(dir, name + ".bin"), init.toString("hex"))
                    await writeFile(join(dir, name + ".runtime.bin"), body.toString("hex"))
                    panics.push({ dir, label, selector, code })
                }
            }
        }
    }
    console.log(checked.size + " distinct pairs checked, " + changes + " altered multipliers refused")
    await localChain(async () => {
        const ordinary = join(tmp, "out/current/OrdinaryCounter")
        await exerciseSubjects(await readImage(ordinary + ".bin"), await readImage(ordinary + ".runtime.bin"))
        for (const variant of Object.keys(programs)) {
            const out = join(tmp, "out", variant)
            for (const name of names) {
                if (variant === "current") await exerciseCounter(out, name)
                else await exerciseChange(out, name, variant)
            }
        }
        for (const panic of panics) await exercisePanic(panic)
    })
} finally {
    await removeFixture(tmp)
}
