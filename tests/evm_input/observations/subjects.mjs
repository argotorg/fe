import assert from "node:assert/strict"
import { readFile, writeFile } from "node:fs/promises"
import { join } from "node:path"
import { invoke } from "../fixtures.mjs"
import { call } from "../local.mjs"

function constructors(creation) {
    // CALLVALUE, ISZERO, PUSH1, target, JUMPI. With PUSH0 in place of
    // CALLVALUE the installer runs even on payment. Replacing ISZERO by
    // JUMPDEST as well makes the conditional jump always fall through.
    assert.equal(creation.subarray(0, 5).toString("hex"), "3415600857")
    const install = Buffer.from(creation)
    install[0] = 0x5f
    const reject = Buffer.from(install)
    reject[1] = 0x5b
    return { install, reject }
}

export async function checkSubjects(ct, creation, runtime, verify) {
    const { install, reject } = constructors(creation)
    assert.equal(verify(install, runtime), 101)
    assert.equal(verify(reject, runtime), 100)
    const manifest = join(ct, "fe.toml")
    const path = join(ct, "src/lib.fe")
    const original = await readFile(path, "utf8")
    const config = await readFile(manifest, "utf8")
    await writeFile(manifest, config.replace("assets = [", 'assets = ["other.bin", "suffix.bin", '))
    const extra = `const fn other() -> Inputs<Asset> uses (Assets) {
    Inputs { creation: open("other.bin"), runtime: open("suffix.bin") }
}
`
    const divided = original.replace("const ENTRY: Piece<0, 12> uses (Assets) = check::inspect(inputs())",
        extra + `
const FREE: Piece<0, 1> uses (Assets) = check::inspect(inputs())
const PAID: Piece<1, 2> uses (Assets) = check::inspect(other())
const ENTRY: Piece<2, 12> uses (Assets) = check::inspect(inputs())`)
        .replace("ENTRY.followed_by(ADD)", "FREE.followed_by(PAID).followed_by(ENTRY).followed_by(ADD)")
    assert.ok(divided.includes("const PAID: Piece<1, 2>"))
    const relabeled = original.replace("const ENTRY:", extra + "\nconst ENTRY:")
        .replace("check::finish(\n    inputs(),", "check::finish(\n    other(),")

    async function test(label, source, first, second, suffix, ok = false) {
        await writeFile(path, source)
        await writeFile(join(ct, "creation.bin"), first)
        await writeFile(join(ct, "runtime.bin"), runtime)
        await writeFile(join(ct, "other.bin"), second)
        await writeFile(join(ct, "suffix.bin"), suffix)
        const result = invoke("check", ct)
        assert.equal(result.status, ok ? 0 : 1, result.output)
        if (!ok) assert.match(result.output, /checked images differ/)
        console.log(label + (ok ? " accepted" : " refused"))
    }

    await test("equal contents at different paths", divided, creation, creation, runtime, true)
    await test("complementary broken constructors", divided, install, reject, runtime)
    // The paid path rejects before the changed code can be observed.
    const changed = Buffer.from(creation)
    assert.equal(changed.at(-1), 0xf3)
    changed[changed.length - 1] = 0x00
    await test("last byte changed", divided, creation, changed, changed.subarray(-runtime.length))
    await test("same creation with a shorter suffix", divided, creation, creation, runtime.subarray(-1))
    await test("whole result applied to another image", relabeled, creation, install, runtime)
    await writeFile(path, original)
    await writeFile(manifest, config)
}

export async function exerciseSubjects(creation, runtime) {
    const { install, reject } = constructors(creation)
    for (const value of ["0x0", "0x1"]) {
        assert.equal(await call(undefined, install.toString("hex"), value), "return 0x" + runtime.toString("hex"))
        assert.equal(await call(undefined, reject.toString("hex"), value), "revert 0x")
    }
    console.log("On the EVM, one constructor always installed and the other always reverted")
}
