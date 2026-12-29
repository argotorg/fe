import assert from "node:assert/strict"
import { spawnSync } from "node:child_process"
import { readdir, rmdir, unlink } from "node:fs/promises"
import { join } from "node:path"

const fe = process.env.FE ?? "fe"

export function invoke(...args) {
    const { status, stdout, stderr, error } = spawnSync(
        fe, ["--color", "never", ...args], { encoding: "utf8" },
    )
    if (error) throw error
    const output = stdout + stderr
    assert.doesNotMatch(output, /panicked|internal compiler error/)
    return { status, output }
}

// This filesystem returns EAGAIN on attempts to remove nonempty directories.
// Remove the fixture files first, without following symlinks.
export async function removeFixture(path) {
    for (const file of await readdir(path, { withFileTypes: true })) {
        const child = join(path, file.name)
        if (file.isDirectory()) await removeFixture(child)
        else await unlink(child)
    }
    await rmdir(path)
}
