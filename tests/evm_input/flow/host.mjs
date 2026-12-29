import assert from "node:assert/strict"
import { readFile } from "node:fs/promises"
import { join } from "node:path"
import { pathToFileURL } from "node:url"

import { MAX_TEXT_BYTES, instantiate } from "../../../examples/wasm/host.mjs"

// The host supplies bytes. Only the guest interprets the program or decides
// whether a proposed offset witnesses the required operation.
export async function loadChecker(dir) {
    const bytes = await readFile(join(dir, "check_entries.wasm"))
    const manifest = JSON.parse(await readFile(join(dir, "check_entries.manifest.json"), "utf8"))
    const module = await WebAssembly.compile(bytes)
    for (const entry of WebAssembly.Module.imports(module)) {
        assert.deepEqual(entry, { module: "env", name: "__fe_revert", kind: "function" })
    }
    const guest = await instantiate(bytes, { manifest })
    return (program, sites, split = Math.min(program.length, MAX_TEXT_BYTES)) => {
        assert.ok(Number.isInteger(split) && split >= 0 && split <= program.length)
        assert.ok(split <= MAX_TEXT_BYTES && program.length - split <= MAX_TEXT_BYTES,
            "the program must fit in two host buffers")
        const result = guest.call("verify", program.subarray(0, split), program.subarray(split), sites)
        guest.host.assertNoOpenHandles()
        return result
    }
}

if (process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url) {
    const [, , dir, program, sites] = process.argv
    assert.ok(dir && program && sites, "usage: node host.mjs MODULE_DIR PROGRAM.sona SITES.bin")
    const check = await loadChecker(dir)
    const result = check(await readFile(program), await readFile(sites))
    if (result === 0) {
        console.log("accepted")
    } else if (result === 16) {
        console.error("rejected, Fe verdict 16, handler restores argument order but the request fields changed")
        process.exitCode = 1
    } else {
        console.error("rejected, Fe verdict " + result)
        process.exitCode = 1
    }
}
