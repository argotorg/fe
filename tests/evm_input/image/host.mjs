import assert from "node:assert/strict"
import { readFile } from "node:fs/promises"
import { join } from "node:path"
import { pathToFileURL } from "node:url"
import { instantiate } from "../../../examples/wasm/host.mjs"

// Fe's .bin files contain hex digits. Buffer.from alone silently accepts a
// malformed prefix, so check the entire string before converting it.
export async function readImage(path) {
    const text = (await readFile(path, "utf8")).trim()
    assert.ok(text.length % 2 === 0 && /^[0-9a-fA-F]+$/.test(text), "invalid image " + path)
    return Buffer.from(text, "hex")
}

export async function loadVerifier(dir, name) {
    const bytes = await readFile(join(dir, name + ".wasm"))
    const manifest = JSON.parse(await readFile(join(dir, name + ".manifest.json"), "utf8"))
    const module = await WebAssembly.compile(bytes)
    for (const entry of WebAssembly.Module.imports(module)) {
        assert.deepEqual(entry, { module: "env", name: "__fe_revert", kind: "function" })
    }
    const guest = await instantiate(bytes, { manifest })
    return (...images) => {
        const verdict = guest.call("verify", ...images)
        guest.host.assertNoOpenHandles()
        return verdict
    }
}

export async function loadChecker(dir) {
    const verify = await loadVerifier(dir, "check_image")
    return (creation, runtime, split = Buffer.alloc(0)) => verify(creation, runtime, split)
}

if (process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url) {
    const [, , moduleDir, creation, runtime, split] = process.argv
    assert.ok(moduleDir && creation && runtime,
        "usage: node host.mjs MODULE_DIR CREATION.bin RUNTIME.bin [8_HEX_DIGITS]")
    if (split !== undefined) assert.match(split, /^[0-9a-fA-F]{8}$/)
    const verify = await loadChecker(moduleDir)
    const verdict = verify(await readImage(creation), await readImage(runtime), Buffer.from(split ?? "", "hex"))
    if (verdict === 0) {
        console.log("accepted")
    } else {
        if (verdict === 1) console.error("unverified input format or runtime suffix")
        else if (verdict === 2) console.error("checked images differ")
        else if (verdict >= 200) console.error("inconclusive for case " + (verdict - 200))
        else console.error("different outcome for case " + (verdict - 100))
        process.exitCode = 1
    }
}
