import assert from "node:assert/strict"
import { copyFile, mkdir, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { fileURLToPath } from "node:url"
import { invoke } from "../fixtures.mjs"

const shared = fileURLToPath(new URL("./", import.meta.url))

export function build(...args) {
    const result = invoke("build", ...args)
    assert.equal(result.status, 0, result.output)
}

// Each example supplies its own input type, semantics and observations.
// The two evaluators differ only in how they read bytes and report results.
export async function prepareChecker(tmp, example, name, extra = []) {
    const ct = join(tmp, "ct")
    const portable = join(tmp, "portable")
    const wasm = join(tmp, "wasm")
    for (const dir of [ct, portable]) {
        const src = join(dir, "src")
        await mkdir(src, { recursive: true })
        for (const file of ["check.fe", "code.fe", "frame.fe", "word.fe"]) {
            await copyFile(join(shared, "src", file), join(src, file))
        }
        for (const file of ["analysis.fe", "machine.fe", "spec.fe", ...extra]) {
            await copyFile(join(example, "src", file), join(src, file))
        }
        await copyFile(join(example, dir === ct ? "ct.fe" : "wasm.fe"), join(src, "lib.fe"))
    }
    await copyFile(join(shared, "guest.fe"), join(portable, "src/guest.fe"))
    await copyFile(join(example, "fe.toml.in"), join(ct, "fe.toml"))
    await writeFile(join(portable, "fe.toml"), '[ingot]\nname = "' + name + '"\nversion = "0.1.0"\n')
    build("--backend", "wasm", "--emit", "wasm", "--out-dir", wasm, portable)
    return { ct, wasm }
}
