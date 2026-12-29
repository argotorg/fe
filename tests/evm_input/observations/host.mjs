import assert from "node:assert/strict"
import { pathToFileURL } from "node:url"
import { loadVerifier, readImage } from "../image/host.mjs"

export const loadCounter = dir => loadVerifier(dir, "check_counter")

export function diagnostic(verdict) {
    if (verdict === 2) return "checked images differ"
    if (verdict === 1) return "unverified input format or runtime suffix"
    const checks = [
        "cannot verify counter exit",
        "cannot verify stored counter",
        "cannot verify counter reply",
        "cannot verify counter overflow handling",
        "counter analysis is inconclusive",
    ]
    const reason = checks[Math.floor(verdict / 100) - 1]
    assert.ok(reason && verdict % 100 < 20, "unknown counter verdict")
    return reason
}

if (process.argv[1] && pathToFileURL(process.argv[1]).href === import.meta.url) {
    const [, , moduleDir, creation, runtime] = process.argv
    assert.ok(moduleDir && creation && runtime && process.argv.length === 5,
        "usage: node host.mjs MODULE_DIR CREATION.bin RUNTIME.bin")
    const check = await loadCounter(moduleDir)
    const verdict = check(await readImage(creation), await readImage(runtime))
    if (verdict === 0) {
        console.log("accepted")
    } else {
        const row = verdict < 100 ? "" : " in case " + (verdict % 100)
        console.error(diagnostic(verdict) + row)
        process.exitCode = 1
    }
}
